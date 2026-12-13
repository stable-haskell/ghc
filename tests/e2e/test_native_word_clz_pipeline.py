# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Original clz# mixed-representation pipeline acceptance (BET/UNRUN).

Inside the existing admitted resource controller, select only with a compatible
newly built installed native CLI and caller-bound compiler sandbox:
  python3 -B tests/e2e/test_native_word_clz_pipeline.py NativeWordClzPipeline.test_Word
Missing admission/profile FAILS before children. The historical651 compiler
cannot qualify this family. Core/route strict checks and installation remain
external prerequisites, never silently built or counted by this test.

The corrected FIRST fixture is immutable: 23 inputs, original NOINLINE
rawClz :: Word# -> Word#, full Word stdout without masking. Fresh pinned
GHC -O1 compiles and runs FIRST, with an independent integer high-to-low scan
checking every observation. The compatible installed source pipeline must
capture/select that exact direct worker, emit the 54-op v1.4 plan and prove
actual full-ID/ordinal/bN/class/receipt/recorded entry/runMainIO bindings.
Two standalone copied-only JAR launches must match all native bytes/status
and empty runtime stderr. Cached Hello/docs/plans, narrow64 fallbacks, or
ordinary fallback cannot qualify. Original source shape/auto eligibility
remains BET until capture.

Reuse the unchanged Clz64 binding adapter and original Clz16 execution code
with pure family callbacks only. Both driver files and callback source are
byte-bound; child/compiler/oracle/sandbox/CPU/process/cleanup functions are
identical. Cosmetic Clz64 temporary names remain inherited. No second pipeline
or supervisor is introduced. Pure synthetic receipts/models are not native,
compiler or JVM qualification. All actual execution remains UNRUN.
"""
from __future__ import annotations

import ast
import copy
import hashlib
import importlib.util
import io
import json
import os
import re
import struct
import sys
import types
import unittest
import zipfile
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("clz64_binding_driver_for_clz",
    ROOT / "tests/e2e/test_native_word_clz64_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
reused = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = reused
SPEC.loader.exec_module(reused)
runtime, common = reused.runtime, reused.common
tree_helpers, canonical, shared = reused.tree_helpers, reused.canonical, reused.shared
PLAN_PATH, RECEIPT_PATH, DOC_PATH = reused.PLAN_PATH, reused.RECEIPT_PATH, reused.DOC_PATH
SOURCE = "native-hs/plan/fixtures/plan-word-clz/word/Main.hs"
SOURCE_SHA256 = "f465bb0b9d768cdaa7fb94aa5bb23da84a94ae1b795ba70e985870d17acb90c2"
PROBE_COUNT = 23
MASK64 = (1 << 64) - 1


def _sha(data):
    return hashlib.sha256(data).hexdigest()


def _fixture(test):
    path = ROOT / SOURCE
    test.assertTrue(path.is_file(), "missing immutable FIRST clz fixture")
    source = path.read_bytes()
    test.assertEqual(_sha(source), SOURCE_SHA256, "FIRST source must not change to force capture")
    text = source.decode("utf-8")
    test.assertEqual(text.count("{-# NOINLINE rawClz #-}"), 1)
    test.assertIn("rawClz :: Word# -> Word#", text)
    test.assertIn("rawClz x = clz# x", text)
    test.assertIn("observe (W# bits) = show (W# (rawClz bits))", text)
    match = re.search(r"mapM_ \(putStrLn \. observe\)\s*(\[[^\]]+\])", text)
    test.assertIsNotNone(match, "original static edge input pool changed")
    probes = tuple(ast.literal_eval(match.group(1)))
    test.assertEqual(len(probes), PROBE_COUNT)
    test.assertTrue(all(type(n) is int and 0 <= n <= MASK64 for n in probes))
    return path, source, probes


def _count(value):
    # Independent ORIGINAL-bit scan; no Double exponent normalization identity.
    return next((count for count, bit in enumerate(range(63, -1, -1)) if (value >> bit) & 1), 64)


def _check_output(test, probes, data):
    rows = data.split(b"\n")
    if len(rows) != PROBE_COUNT + 1 or rows[-1] != b"":
        raise ValueError("expected 23 unmodified full Word observations plus final LF")
    test.assertEqual(len(probes), PROBE_COUNT)
    for index, (row, probe) in enumerate(zip(rows[:-1], probes)):
        if re.fullmatch(rb"(?:0|[1-9][0-9]?)", row) is None:
            raise ValueError("not a canonical full Word clz count")
        test.assertEqual(int(row), _count(probe), f"original full Word count at input {index}")
    return rows[:-1]


def _expected_code():
    def op(opcode, **fields):
        return {"op": opcode, **fields}
    def li(n):
        return op("ldc_int", value=n)
    def ll(n):
        return op("ldc_long", value=str(n))
    def load(n):
        return op("lload", slot=n)
    def store(n):
        return op("lstore", slot=n)
    return [op("label", name="entry", initialized=[0, 1]), op("aload", slot=1), shared._getfield(), li(0), op("laload"), store(2),
        load(2), li(52), op("lushr"), store(6), load(6), ll(0), op("lcmp"), op("ifeq", target="low"),
        ll(982), store(4), op("goto", target="normalize"), op("label", name="low", initialized=[0, 1, 2, 6]),
        load(2), ll(4503599627370495), op("land"), store(6), ll(1034), store(4),
        op("label", name="normalize", initialized=[0, 1, 2, 4, 6]),
        load(6), ll(4607182418800017408), op("ladd"), op("long_bits_to_double"),
        ll(-4616189618054758400), op("long_bits_to_double"), op("dadd"), op("double_to_raw_long_bits"),
        li(52), op("lushr"), store(6), load(4), load(6), op("lsub"), store(4),
        load(4), ll(64), op("lcmp"), op("iflt", target="done"), ll(64), store(4),
        op("label", name="done", initialized=[0, 1, 2, 4, 6]),
        op("aload", slot=1), shared._getfield(), li(0), load(4), op("lastore"), li(2), op("ireturn")]


def _physical_result(code, value):
    """Small independent physical-stack model, never an execution substitute."""
    labels = {row["name"]: i for i, row in enumerate(code) if row["op"] == "label"}
    if len(labels) != 4 or len(code) != 54:
        raise ValueError("physical bounds/labels changed")
    stack, slots, output = [], {0: ("ref", "receiver"), 1: ("ref", "fiber")}, None
    pc = peak = steps = 0
    def push(kind, data):
        nonlocal peak
        stack.append((kind, data))
        peak = max(peak, sum(2 if k in ("long", "double") else 1 for k, _ in stack))
    def pop(kind):
        k, data = stack.pop()
        if k != kind:
            raise ValueError("typed operand mismatch")
        return data
    def signed(n, bits):
        n &= (1 << bits) - 1
        return n - (1 << bits) if n & (1 << (bits - 1)) else n
    def jump(target):
        dest = labels[target]
        if dest <= pc or stack:
            raise ValueError("backward branch or nonempty branch stack")
        return dest
    while pc < len(code):
        steps += 1
        if steps > 128:
            raise ValueError("bounded model exceeded")
        row = code[pc]
        op = row["op"]
        if op == "label":
            if stack or row["initialized"] != sorted(slots):
                raise ValueError("exact initialized set/empty-stack mismatch")
        elif op == "aload":
            kind, data = slots[row["slot"]]
            if kind != "ref":
                raise ValueError("reference slot mismatch")
            push(kind, data)
        elif op == "getfield":
            if pop("ref") != "fiber":
                raise ValueError("wrong Fiber bank")
            push("ref", "words")
        elif op == "ldc_int":
            if type(row["value"]) is not int or not -(1 << 31) <= row["value"] < 1 << 31:
                raise ValueError("int literal")
            push("int", row["value"])
        elif op == "ldc_long":
            push("long", int(row["value"]) & MASK64)
        elif op == "laload":
            if pop("int") != 0 or pop("ref") != "words":
                raise ValueError("wrong input bank/index")
            push("long", value & MASK64)
        elif op == "lload":
            kind, data = slots[row["slot"]]
            if kind != "long":
                raise ValueError("long slot mismatch")
            push(kind, data)
        elif op == "lstore":
            slots[row["slot"]] = ("long", pop("long"))
        elif op in ("land", "ladd", "lsub"):
            right, left = pop("long"), pop("long")
            push("long", {"land": lambda: left & right, "ladd": lambda: left + right,
                          "lsub": lambda: left - right}[op]() & MASK64)
        elif op == "lushr":
            distance, data = pop("int"), pop("long")
            push("long", data >> (distance & 63))
        elif op == "lcmp":
            right, left = signed(pop("long"), 64), signed(pop("long"), 64)
            push("int", (left > right) - (left < right))
        elif op in ("ifeq", "ifne", "iflt"):
            predicate = pop("int")
            take = {"ifeq": predicate == 0, "ifne": predicate != 0, "iflt": predicate < 0}[op]
            if take:
                pc = jump(row["target"])
                continue
        elif op == "goto":
            pc = jump(row["target"])
            continue
        elif op == "long_bits_to_double":
            push("double", struct.unpack(">d", struct.pack(">Q", pop("long")))[0])
        elif op == "dadd":
            right, left = pop("double"), pop("double")
            push("double", left + right)
        elif op == "double_to_raw_long_bits":
            push("long", struct.unpack(">Q", struct.pack(">d", pop("double")))[0])
        elif op == "lastore":
            output = pop("long")
            if pop("int") != 0 or pop("ref") != "words":
                raise ValueError("wrong result bank/index")
        elif op == "ireturn":
            if pop("int") != 2 or stack or output is None:
                raise ValueError("not w0/RETURN2")
            return output, peak
        else:
            raise ValueError("unknown model opcode")
        pc += 1
    raise ValueError("missing return")


def _stack_peak_words(code):
    return max(_physical_result(code, n)[1] for n in (0, 1, (1 << 52), (1 << 63)))


def _check_receipt(test, jar, source):
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"required private evidence missing/duplicated: {path}")
        plan_bytes, receipt_bytes, doc_bytes = archive.read(PLAN_PATH), archive.read(RECEIPT_PATH), archive.read(DOC_PATH)
        plan, receipt = common._json(plan_bytes), common._json(receipt_bytes)
        document = canonical.parse(doc_bytes)
        test.assertEqual(canonical.render(document), doc_bytes, "captured document is not canonical")
        test.assertEqual(set(plan), shared.PLAN_KEYS)
        test.assertEqual(set(receipt), shared.RECEIPT_KEYS)
        test.assertIs(type(plan.get("plan_schema")), int)
        test.assertEqual(plan.get("plan_schema"), 1)
        test.assertIs(type(receipt.get("plan_receipt_schema")), int)
        test.assertEqual(receipt.get("plan_receipt_schema"), 1)
        test.assertEqual(plan.get("profile"), "mplan-blockInt-v1")
        test.assertEqual(plan.get("descriptor"), "(Lghcjvm/rts/Fiber;)I")
        test.assertTrue(common._same(plan.get("limits"), {"max_slots": 16, "max_instructions": 64, "max_labels": 16}))
        test.assertTrue(common._same(plan.get("reserved"), [
            {"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
            {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}]))
        test.assertTrue(common._same(plan.get("slots"), [
            {"start": 2, "cat": 2, "type": "long"}, {"start": 4, "cat": 2, "type": "long"},
            {"start": 6, "cat": 2, "type": "long"}]))
        test.assertEqual(plan.get("regions"), [])
        test.assertEqual(plan.get("source_meta"), {})
        test.assertTrue(common._same(plan.get("code"), _expected_code()))
        test.assertEqual(len(plan["code"]), 54)
        test.assertEqual(_stack_peak_words(plan["code"]), 4)
        test.assertEqual(sum(op["op"] == "label" for op in plan["code"]), 4)
        admission = plan.get("admission")
        test.assertEqual(set(admission), shared.ADMISSION_KEYS)
        test.assertEqual(admission.get("gate"), "native-plan-v1.4")
        worker = plan.get("worker")
        test.assertEqual(set(worker), shared.WORKER_KEYS)
        test.assertTrue(all(isinstance(worker.get(k), str) and worker[k] for k in shared.WORKER_KEYS))
        test.assertEqual((worker["unit"], worker["module"], worker["name"], worker["ns"]),
                         ("main", "Main", "rawClz", "v"))
        test.assertEqual(document.get("format"), "jstg")
        test.assertEqual(document.get("version"), "2.2-draft")
        test.assertTrue(common._same(document.get("module"), {"unit": "main", "name": "Main"}))
        identity = next(e["binder"]["id"] for e in tree_helpers._top_entries(document)
                        if e["binder"]["id"].get("unit") == "main"
                        and e["binder"]["id"].get("module") == "Main"
                        and e["binder"]["id"].get("name") == "rawClz"
                        and e["binder"]["id"].get("ns") == "v")
        test.assertTrue(common._identity(identity), "selected worker identity is incomplete")
        test.assertTrue(all(common._same(identity.get(k), worker[k]) for k in shared.WORKER_KEYS))
        test.assertTrue(common._same(admission.get("worker"), worker), "admission worker must equal selected plan worker")
        entries = [e for e in tree_helpers._top_entries(document)
                   if all(common._same(e["binder"]["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(entries), 1, "selected full worker identity must be unique")
        top = entries[0]["binder"]
        test.assertTrue(common._same(top.get("reps"), ["lifted"]))
        test.assertIs(type(top.get("exported")), bool)
        rhs = entries[0]["rhs"]
        test.assertEqual(set(rhs), {"kind", "update", "ccs", "free", "args", "body", "type_reps"})
        test.assertEqual(rhs.get("kind"), "closure")
        test.assertEqual(set(rhs["body"]), {"e", "op", "args", "result_reps"})
        test.assertEqual(rhs["body"]["e"], "op")
        test.assertNotIn("dead_end", rhs)
        test.assertEqual(len(rhs["args"]), 1, "clz# worker must have exactly one formal")
        formal = rhs["args"][0]
        test.assertEqual(set(formal), {"id", "reps"}, "formal must not carry export metadata")
        test.assertTrue(common._local(formal["id"]), "formal identity must be a local")
        test.assertTrue(common._same(formal["reps"], ["word"]))
        test.assertTrue(common._ordinal(formal["id"].get("ord")))
        test.assertTrue(common._same(rhs["type_reps"], ["word"]))
        test.assertTrue(common._same(rhs["body"]["result_reps"], ["word"]))
        test.assertTrue(common._same(rhs["body"]["op"], {"k": "primop", "name": "clz#"}))
        test.assertTrue(common._same(rhs["body"]["args"], [{"var": formal["id"]}]))
        test.assertEqual(rhs["free"], [])
        test.assertEqual(rhs["update"], "reentrant")
        test.assertIn(rhs["ccs"], ("current", "dont-care"))
        for item in (plan, plan["admission"]):
            test.assertEqual(item.get("doc_sha256"), _sha(doc_bytes))
            test.assertEqual(item.get("source_sha256"), _sha(source))
        test.assertEqual(receipt.get("source_sha256"), _sha(source))
        test.assertEqual(receipt.get("plan_sha256"), _sha(plan_bytes))
        test.assertTrue(common._same(receipt.get("worker"), worker))
        method = plan.get("method")
        test.assertEqual(set(method), {"owner", "name"})
        test.assertEqual(method["owner"], "hs/main/Main")
        test.assertRegex(method["name"], r"^b(?:0|[1-9][0-9]*)$")
        test.assertLessEqual(len(method["name"]), 11)
        test.assertLessEqual(int(method["name"][1:]), 2147483647)
        emitted = receipt.get("emitted_class")
        test.assertEqual(emitted, method["owner"] + ".class")
        link_path = method["owner"] + ".link.json"
        for path in (emitted, link_path):
            test.assertEqual(names.count(path), 1)
        class_bytes = archive.read(emitted)
        test.assertTrue(class_bytes.startswith(b"\xca\xfe\xba\xbe"))
        test.assertEqual(receipt.get("class_sha256"), _sha(class_bytes))
        link = common._json(archive.read(link_path))
        test.assertEqual((link.get("format"), link.get("version"), link.get("rts_abi")),
                         ("ghc-jvm-link", 3, "ghc-jvm-rts-0.4-draft"))
        test.assertIs(type(link.get("version")), int)
        test.assertEqual((link.get("unit"), link.get("module"), link.get("class")),
                         ("main", "Main", method["owner"]))
        selected = [b for b in link.get("bindings", []) if isinstance(b, dict)
                    and all(common._same(b.get("id", {}).get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(selected), 1)
        test.assertTrue(common._same(selected[0].get("id"), identity))
        test.assertEqual(selected[0].get("kind"), "function")
        test.assertNotIn("refusal", selected[0])
        test.assertIs(type(selected[0].get("arity")), int)
        test.assertEqual(selected[0].get("arity"), 1)
        test.assertTrue(common._same(selected[0].get("arg_reps"), ["word"]))
        test.assertTrue(common._same(selected[0].get("result_reps"), ["word"]))
        test.assertTrue(common._ordinal(selected[0].get("label")))
        test.assertLessEqual(selected[0]["label"], 2147483647)
        test.assertEqual("b" + str(selected[0].get("label")), method["name"])
        entry = tree_helpers._check_entry(test, archive, names, document)
        common._require_reachable(test, document, identity)
        return {"worker": worker, "identity": identity, "method": method, "entry": entry,
                "doc_sha256": _sha(doc_bytes), "plan_sha256": _sha(plan_bytes),
                "receipt_sha256": _sha(receipt_bytes), "class_sha256": _sha(class_bytes)}


REUSED_FILES = {"clz64_binding_driver": Path(reused.__file__), "clz16_runtime_driver": Path(runtime.__file__),
                "clz32_binding_driver": Path(reused.reused.__file__)}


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
    # Reuse the original binding adapter too, without changing either module.
    scope = dict(reused._bound_driver.__globals__, __file__=__file__,
                 _fixture=_fixture, _check_output=_check_output, _check_receipt=_check_receipt,
                 SOURCE_SHA256=SOURCE_SHA256, _family_binding=_family_binding,
                 _assert_family_bindings=_assert_family_bindings)
    return types.FunctionType(reused._bound_driver.__code__, scope)()


class NativeWordClzPipeline(unittest.TestCase):
    def test_Word(self):
        _bound_driver()(self)


class WordClzEvidenceChecks(unittest.TestCase):
    source = b"synthetic receipt source; never native evidence\n"

    def _archive(self, *, plan_change=None, document_change=None, entry_change=None,
                 receipt_change=None, link_bytes=None):
        document = tree_helpers._sample_document()
        raw = document["bindings"][0]["binds"][0]
        identity = raw["binder"]["id"]
        identity.update(unit="main", module="Main", name="rawClz", ns="v")
        formal = {"entity": "binding", "name": "x", "ns": "v", "ord": 0}
        rhs = raw["rhs"]
        rhs.update(update="reentrant", ccs="dont-care", free=[], args=[{"id": formal, "reps": ["word"]}], type_reps=["word"])
        rhs["body"] = {"e": "op", "op": {"k": "primop", "name": "clz#"},
                        "args": [{"var": copy.deepcopy(formal)}], "result_reps": ["word"]}
        # Route the synthetic recorded entry to the selected worker so the
        # shared full-identity reachability helper has a positive control.
        document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [{"var": copy.deepcopy(identity)}]
        if document_change:
            document_change(document)
        doc_bytes = canonical.render(document)
        worker = {key: identity[key] for key in shared.WORKER_KEYS}
        class_bytes = b"\xca\xfe\xba\xbe synthetic; never loaded"
        method = {"owner": "hs/main/Main", "name": "b7"}
        plan = {"plan_schema": 1, "profile": "mplan-blockInt-v1", "descriptor": "(Lghcjvm/rts/Fiber;)I",
                "worker": worker, "method": method, "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source),
                "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
                "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                             {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
                "slots": [{"start": 2, "cat": 2, "type": "long"}, {"start": 4, "cat": 2, "type": "long"},
                          {"start": 6, "cat": 2, "type": "long"}],
                "regions": [], "source_meta": {}, "code": _expected_code(),
                "admission": {"worker": copy.deepcopy(worker), "gate": "native-plan-v1.4",
                              "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(self.source)}}
        if plan_change:
            plan_change(plan)
        # This synthetic protocol fixture is not producer/FullValidation proof.
        plan_bytes = json.dumps(plan, sort_keys=True, separators=(",", ":")).encode()
        receipt = {"plan_receipt_schema": 1, "worker": copy.deepcopy(worker), "source_sha256": _sha(self.source),
                   "plan_sha256": _sha(plan_bytes), "emitted_class": method["owner"] + ".class",
                   "class_sha256": _sha(class_bytes)}
        if receipt_change:
            receipt_change(receipt)
        link = {"format": "ghc-jvm-link", "version": 2, "rts_abi": "ghc-jvm-rts-0.4-draft",
                "unit": "main", "module": "Main", "class": method["owner"],
                "bindings": [{"id": copy.deepcopy(identity), "kind": "function", "label": 7,
                              "arity": 1, "arg_reps": ["word"], "result_reps": ["word"]}]}
        entry = copy.deepcopy(tree_helpers.EXPECTED_ENTRY)
        if entry_change:
            entry_change(entry)
        values = {PLAN_PATH: plan_bytes, RECEIPT_PATH: canonical.render(receipt), DOC_PATH: doc_bytes,
                  method["owner"] + ".class": class_bytes,
                  method["owner"] + ".link.json": link_bytes if link_bytes is not None else json.dumps(link).encode(),
                  tree_helpers.ENTRY_PATH: canonical.render(entry),
                  "ghcjvm/rts/JarMain.class": b"synthetic launcher",
                  "META-INF/MANIFEST.MF": b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n\r\n"}
        jar = io.BytesIO()
        with zipfile.ZipFile(jar, "w") as archive:
            for path, payload in values.items():
                archive.writestr(path, payload)
        jar.seek(0)
        return jar

    def test_corrected_first_fixture_and_independent_full_word_output(self):
        _, source, probes = _fixture(self)
        self.assertEqual(len(probes), 23)
        self.assertEqual((probes[0], probes[1], probes[6]), (0, MASK64, 1 << 63))
        self.assertEqual([_count(n) for n in (0, 1, 2, 3, 1 << 52, 1 << 63, MASK64)],
                         [64, 63, 62, 62, 11, 0, 0])
        self.assertEqual([_count(n) for n in probes],
                         [64, 0, 63, 62, 62, 1, 0, 12, 11, 12, 12, 11, 11, 0, 3,
                          0, 48, 32, 31, 31, 0, 1, 0])
        data = b"".join(f"{_count(n)}\n".encode() for n in probes)
        self.assertEqual(len(_check_output(self, probes, data)), 23)
        for head in (b"0", b"+64", b"064", b"-1", b"18446744073709551615", b"64.0"):
            with self.subTest(head=head), self.assertRaises((AssertionError, ValueError)):
                _check_output(self, probes, head + b"\n" + data.split(b"\n", 1)[1])
        for bad in (data[:-1], data + b"\n", data.replace(b"\n", b"\r\n")):
            with self.assertRaises(ValueError):
                _check_output(self, probes, bad)
        self.assertEqual(_sha(source), SOURCE_SHA256)

    def test_exact_54_op_physical_model_against_original_bit_scan(self):
        _, _, probes = _fixture(self)
        code = _expected_code()
        self.assertEqual(len(code), 54)
        self.assertEqual([(i, row["name"], row["initialized"]) for i, row in enumerate(code) if row["op"] == "label"],
            [(0, "entry", [0, 1]), (17, "low", [0, 1, 2, 6]),
             (24, "normalize", [0, 1, 2, 4, 6]), (46, "done", [0, 1, 2, 4, 6])])
        self.assertEqual(code[25:36], [
            {"op": "lload", "slot": 6}, {"op": "ldc_long", "value": "4607182418800017408"}, {"op": "ladd"},
            {"op": "long_bits_to_double"}, {"op": "ldc_long", "value": "-4616189618054758400"},
            {"op": "long_bits_to_double"}, {"op": "dadd"}, {"op": "double_to_raw_long_bits"},
            {"op": "ldc_int", "value": 52}, {"op": "lushr"}, {"op": "lstore", "slot": 6}])
        values = probes + tuple(((1 << n) + delta) & MASK64 for n in range(64) for delta in (-1, 0, 1))
        for value in values:
            actual, peak = _physical_result(code, value)
            self.assertEqual(actual, _count(value), hex(value))
            self.assertEqual(peak, 4)

    def test_discriminating_split_mask_base_magic_exponent_and_clamp_mutants(self):
        numeric = ((7, "value", 51, 1 << 51), (13, "op", "ifne", 1),
                   (14, "value", "981", 1 << 52), (19, "value", str((1 << 51) - 1), 1 << 51),
                   (22, "value", "1033", 1), (26, "value", "4607182418800017409", 1),
                   (33, "value", 51, 1), (43, "op", "ifeq", 1), (44, "value", "63", 0))
        for index, key, value, probe in numeric:
            code = _expected_code()
            code[index][key] = value
            with self.subTest(index=index):
                self.assertNotEqual(_physical_result(code, probe)[0], _count(probe))
        # Zero remains an equivalence for reversed split selection because both
        # resulting zero-payload paths clamp64; input1 is the numeric witness.
        equivalent = _expected_code()
        equivalent[13]["op"] = "ifne"
        self.assertEqual(_physical_result(equivalent, 0)[0], 64)
        for index, key, value in ((17, "initialized", [0, 1, 2]),
                                  (24, "initialized", [0, 1, 2, 6]),
                                  (46, "initialized", [0, 1, 2, 4]),
                                  (16, "target", "entry"), (31, "op", "ladd"), (52, "value", 0)):
            code = _expected_code()
            code[index][key] = value
            with self.subTest(index=index), self.assertRaises((ValueError, KeyError)):
                _physical_result(code, 0 if index == 17 else 1 << 52)

    def test_positive_mixed_rep_receipt_is_synthetic_not_capture(self):
        result = _check_receipt(self, self._archive(), self.source)
        self.assertEqual(result["worker"]["name"], "rawClz")
        self.assertEqual(result["method"], {"owner": "hs/main/Main", "name": "b7"})
        self.assertTrue(result["entry"]["entry_reachable_runMainIO"])

    def test_rehashed_gate_plan_bank_initialized_and_typed_refusals(self):
        changes = [lambda p: p["code"][7].update(value=51),
                   lambda p: p["code"][19].update(value="65535"),
                   lambda p: p["code"][13].update(op="ifne"),
                   lambda p: p["code"][46].update(initialized=[0, 1, 2, 4]),
                   lambda p: p["code"][16].update(target="entry"),
                   lambda p: p["slots"][2].update(start=8),
                   lambda p: p["code"][1].update(slot=0),
                   lambda p: p["code"][3].update(value=False),
                   lambda p: p.update(plan_schema=True),
                   lambda p: p["method"].update(name="b07"),
                   lambda p: p["method"].update(owner="hs/main/Other"),
                   lambda p: p["admission"]["worker"].update(name="other")]
        for gate in ("native-plan-v1", "native-plan-v1.1", "native-plan-v1.2", "native-plan-v1.3", "native-plan-vfuture"):
            changes.append(lambda p, gate=gate: p["admission"].update(gate=gate))
        for change in changes:
            with self.subTest(change=change), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, self._archive(plan_change=change), self.source)

    def test_rehashed_mixed_rep_full_identity_shape_and_adjacent_op_refusals(self):
        def rhs(doc):
            return doc["bindings"][0]["binds"][0]["rhs"]
        changes = [lambda d: rhs(d)["args"][0].update(reps=["word64"]),
                   lambda d: rhs(d).update(type_reps=["word64"]),
                   lambda d: rhs(d)["body"].update(result_reps=["word64"]),
                   lambda d: rhs(d)["args"].append(copy.deepcopy(rhs(d)["args"][0])),
                   lambda d: rhs(d)["args"][0].update(exported=False),
                   lambda d: rhs(d)["args"][0]["id"].update(unit="main", module="Main"),
                   lambda d: rhs(d)["args"][0]["id"].update(ord=True),
                   lambda d: rhs(d).update(dead_end=False), lambda d: rhs(d).update(update="updatable"),
                   lambda d: rhs(d).update(ccs="caf"),
                   lambda d: rhs(d).update(free=[rhs(d)["args"][0]["id"]]),
                   lambda d: rhs(d)["body"].update(context={}),
                   lambda d: rhs(d)["body"]["args"][0]["var"].update(ord=1),
                   lambda d: d["bindings"][0]["binds"][0]["binder"].update(reps=["word64"]),
                   lambda d: d["bindings"][0]["binds"][0]["binder"].pop("exported"),
                   lambda d: d.update(version="2.1"), lambda d: d["module"].update(name="Other")]
        for name in ("clz8#", "clz16#", "clz32#", "clz64#", "ctz#", "not#"):
            changes.append(lambda d, name=name: rhs(d)["body"]["op"].update(name=name))
        for change in changes:
            with self.subTest(change=change), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, self._archive(document_change=change), self.source)

    def test_all_top_short_key_collisions_even_string_or_other_ordinal_refuse(self):
        def append_duplicate(doc, string):
            entry = copy.deepcopy(doc["bindings"][0]["binds"][0])
            entry["binder"]["id"]["ord"] = 9
            entry["rhs"]["body"]["op"]["name"] = "clz32#"
            if string:
                doc["bindings"].append({"kind": "string", "binder": entry["binder"], "bytes": "00"})
            else:
                doc["bindings"].append({"kind": "bind", "rec": False, "binds": [entry]})
        for string in (False, True):
            with self.subTest(string=string), self.assertRaises(AssertionError):
                _check_receipt(self, self._archive(document_change=lambda d: append_duplicate(d, string)), self.source)

    def test_hash_entry_link_and_launcher_refusals(self):
        with self.assertRaises(AssertionError):
            _check_receipt(self, self._archive(entry_change=lambda e: e.update(io=False)), self.source)
        for key in ("source_sha256", "plan_sha256", "class_sha256"):
            with self.subTest(key=key), self.assertRaises(AssertionError):
                _check_receipt(self, self._archive(receipt_change=lambda r: r.update({key: "0" * 64})), self.source)
        with self.assertRaises(AssertionError):
            _check_receipt(self, self._archive(receipt_change=lambda r: r.update(plan_receipt_schema=True)), self.source)
        with zipfile.ZipFile(self._archive()) as archive:
            entries = {name: archive.read(name) for name in archive.namelist()}
        def archive_of(values):
            result = io.BytesIO()
            with zipfile.ZipFile(result, "w") as archive:
                for name, payload in values.items():
                    archive.writestr(name, payload)
            result.seek(0)
            return result
        for name in (PLAN_PATH, RECEIPT_PATH, DOC_PATH, tree_helpers.ENTRY_PATH,
                     "ghcjvm/rts/JarMain.class", "hs/main/Main.class"):
            with self.subTest(missing=name), self.assertRaises((AssertionError, KeyError)):
                _check_receipt(self, archive_of({k: v for k, v in entries.items() if k != name}), self.source)
        with self.assertRaises(AssertionError):
            _check_receipt(self, archive_of(dict(entries, **{"META-INF/MANIFEST.MF": b"Main-Class: wrong.Main\r\n\r\n"})), self.source)
        with self.assertRaises(ValueError):
            _check_receipt(self, self._archive(link_bytes=b'{"format":"ghc-jvm-link","format":"other"}'), self.source)
        link = json.loads(entries["hs/main/Main.link.json"])
        for change in (lambda l: l["bindings"][0]["id"].update(ord=7.0),
                       lambda l: l["bindings"][0].update(label=8),
                       lambda l: l["bindings"][0].update(arg_reps=["word64"]),
                       lambda l: l["bindings"][0].update(result_reps=["word64"]),
                       lambda l: l["bindings"].append(copy.deepcopy(l["bindings"][0]))):
            mutant = copy.deepcopy(link)
            change(mutant)
            with self.subTest(change=change), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, self._archive(link_bytes=json.dumps(mutant).encode()), self.source)
        def unreachable(doc):
            doc["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = []
        with self.assertRaises(AssertionError):
            _check_receipt(self, self._archive(document_change=unreachable), self.source)

    def test_original_driver_and_adapter_identity_and_bound_bytes(self):
        driver = _bound_driver()
        self.assertIs(driver.__code__, runtime._run_case.__code__)
        bound = driver.__globals__["common"]
        for name in ("_run_compiler", "_run_native_oracle", "_limited", "demo", "jvm_sandbox", "plan_mvp"):
            self.assertIs(getattr(bound, name), getattr(common, name))
        for name in ("demo", "shared", "plan_mvp", "jvm_sandbox"):
            self.assertIs(driver.__globals__[name], runtime._run_case.__globals__[name])
        for name in ("_fixture", "_check_receipt", "_check_output"):
            self.assertIs(driver.__globals__[name], globals()[name])
        self.assertEqual((runtime.COMPILE_TIMEOUT, common.demo.RUN_TIMEOUT), (300, 120))
        binding = _family_binding(Path(__file__))
        self.assertEqual(binding["reused_sources"], {name: shared._file_binding(p) for name, p in REUSED_FILES.items()})
        _assert_family_bindings(self, {"test": binding})
        for name in REUSED_FILES:
            changed = copy.deepcopy(binding)
            changed["reused_sources"][name]["sha256"] = "0" * 64
            with self.subTest(name=name), self.assertRaises(AssertionError):
                _assert_family_bindings(self, {"test": changed})

    def test_transitive_clz32_adapter_is_bound_live(self):
        # The executed clz64 adapter delegates through the live clz32 module
        # (reused.reused); its file must appear in the binding, established
        # here from the loaded modules themselves rather than REUSED_FILES.
        live = str(Path(reused.reused.__file__).resolve())
        binding = _family_binding(Path(__file__))
        bound = {str(Path(entry["path"]).resolve()) for entry in binding["reused_sources"].values()}
        self.assertIn(live, bound)

    def test_missing_admission_and_profile_fail_before_children_not_skip(self):
        with mock.patch.object(runtime.plan_mvp, "need_leased", side_effect=unittest.SkipTest("not admitted")), \
             mock.patch.object(common.demo, "fresh_work") as fresh, mock.patch.object(common.demo, "run_child") as child:
            with self.assertRaises(AssertionError):
                _bound_driver()(self)
            fresh.assert_not_called()
            child.assert_not_called()
        for value in ("", "relative.sb"):
            with mock.patch.dict(os.environ, {common.PROFILE_ENV: value}, clear=True), \
                 mock.patch.object(runtime.plan_mvp, "need_leased", return_value="/pure/no-child-cli"), \
                 mock.patch.object(common.demo, "fresh_work") as fresh, mock.patch.object(common.demo, "run_child") as child:
                with self.subTest(value=value), self.assertRaises(AssertionError):
                    _bound_driver()(self)
                fresh.assert_not_called()
                child.assert_not_called()

    def test_actual_driver_rejects_resource_launch_signal_and_runtime_failures(self):
        parsed = ast.parse(Path(runtime.__file__).read_text())
        function = next(n for n in parsed.body if isinstance(n, ast.FunctionDef) and n.name == "_run_case")
        checks = [copy.deepcopy(n) for n in ast.walk(function)
                  if isinstance(n, ast.Expr) and isinstance(n.value, ast.Call)
                  and isinstance(n.value.func, ast.Attribute)
                  and n.value.func.attr in ("assertEqual", "assertIsNone") and n.value.args
                  and isinstance(n.value.args[0], ast.Attribute)
                  and isinstance(n.value.args[0].value, ast.Name)
                  and n.value.args[0].value.id in {"compiled", "installed", "native", "result"}]
        self.assertEqual(len(checks), 8)
        code = compile(ast.fix_missing_locations(ast.Module(body=checks, type_ignores=[])), "<actual driver status assertions>", "exec")
        def context():
            return {"test": self, "log": "memory-only", "compiled": types.SimpleNamespace(returncode=0),
                    "installed": types.SimpleNamespace(returncode=0),
                    "native": types.SimpleNamespace(ended=None, status=0, stderr=b"", stdout=b"original\n"),
                    "result": types.SimpleNamespace(returncode=0, stderr=b"", stdout=b"original\n")}
        exec(code, context())
        for name, key in (("compiled", "returncode"), ("installed", "returncode"),
                          ("native", "status"), ("result", "returncode")):
            for status in (-24, -15, 1, 124, 125, 126, 127, 137, 143):
                values = context()
                setattr(values[name], key, status)
                with self.subTest(name=name, status=status), self.assertRaises(AssertionError):
                    exec(code, values)
        for name, key, value in (("native", "ended", "wall-timeout"), ("native", "stderr", b"error"),
                                  ("result", "stderr", b"error"), ("result", "stdout", b"mismatch\n")):
            values = context()
            setattr(values[name], key, value)
            with self.subTest(name=name, key=key), self.assertRaises(AssertionError):
                exec(code, values)

    def test_reused_cleanup_assertions_reject_memory_only_residue(self):
        parsed = ast.parse(Path(runtime.__file__).read_text())
        function = next(n for n in parsed.body if isinstance(n, ast.FunctionDef) and n.name == "_run_case")
        checks = [copy.deepcopy(n) for n in ast.walk(function)
                  if isinstance(n, ast.Expr) and isinstance(n.value, ast.Call)
                  and isinstance(n.value.func, ast.Attribute)
                  and n.value.func.attr in ("assertEqual", "assertTrue")
                  and n.value.args and isinstance(n.value.args[0], ast.Name)
                  and n.value.args[0].id in {"self_delta", "ok", "pids", "assets"}]
        self.assertEqual(len(checks), 4)
        code = compile(ast.fix_missing_locations(ast.Module(body=checks, type_ignores=[])), "<actual driver cleanup assertions>", "exec")
        clean = {"test": self, "self_delta": {"tmp": [], "home": []}, "ok": True, "pids": [], "assets": []}
        exec(code, clean.copy())
        for key, value in (("self_delta", {"tmp": ["leak"], "home": []}), ("ok", False), ("pids", [123]), ("assets", ["leak"])):
            with self.subTest(key=key), self.assertRaises(AssertionError):
                exec(code, {**clean, key: value})


if __name__ == "__main__":
    unittest.main()
