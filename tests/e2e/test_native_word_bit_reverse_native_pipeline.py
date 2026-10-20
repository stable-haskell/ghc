# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Generic-Word bitReverse# native pipeline acceptance (BET/UNRUN).

Inside the existing admitted resource controller, select only with a compatible
newly built installed native CLI and caller-bound compiler sandbox:
  python3 -B tests/e2e/test_native_word_bit_reverse_native_pipeline.py NativeWordBitReverseNativePipeline.test_Word
Missing admission/profile FAILS before children. The historical651 compiler
cannot qualify this family. Core/route strict checks and installation remain
external prerequisites, never silently built or counted by this test.

The owned FIRST fixture is immutable: 47 observations for the original
NOINLINE rawBitReverse :: Word# -> Word# worker (full Word stdout without
masking, W# observer; current 64-bit machine full-64 semantics). Fresh pinned
GHC -O1 compiles and runs FIRST, with an independent mathematical bit-list
reversal checking every observation plus native-GHC walking/alternating/byte
edge pools. The compatible installed source pipeline must capture/select that
exact direct worker, emit the fixed-call 16-op v1.12 lreverse plan and prove
actual full-ID/ordinal/bN/class/receipt/recorded entry/runMainIO bindings. Two
standalone copied-only JAR launches must match all native bytes/status and
empty runtime stderr. Cached Hello/docs/plans or ordinary fallback cannot
qualify. Original source shape/auto eligibility remains BET until capture.
The wide 32/64 lanes and their fixtures are untouched by this lane.

Reuse the unchanged Clz binding-adapter chain and original Clz16 execution
code with pure family callbacks only. Every driver file whose code executes
is byte-bound (this adapter plus clz/clz64/clz32 drivers); child/compiler/
oracle/sandbox/CPU/process/cleanup functions are identical. No second pipeline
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
import sys
import types
import unittest
import zipfile
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("clz_pipeline_binding_driver_for_bitrev_native",
    ROOT / "tests/e2e/test_native_word_clz_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
reused = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = reused
SPEC.loader.exec_module(reused)
runtime, common = reused.runtime, reused.common
tree_helpers, canonical, shared = reused.tree_helpers, reused.canonical, reused.shared
PLAN_PATH, RECEIPT_PATH, DOC_PATH = reused.PLAN_PATH, reused.RECEIPT_PATH, reused.DOC_PATH
MASK64 = (1 << 64) - 1

WORKER = "rawBitReverse"
PRIMITIVE = "bitReverse#"
FIXTURE = "tests/e2e/fixtures/native-bit-reverse-native/Main.hs"
SOURCE_SHA256 = "745cd529b450b8908b19f68ec502abe30a8fb1e6198d37ec4255ab520b80d230"
OBSERVATION_COUNT = 47
FORMAL_REP = "word"
EXPECTED_LEN = 16
GATE = "native-plan-v1.12"
LIMITS = {"max_slots": 16, "max_instructions": 64, "max_labels": 16}


def _sha(data):
    return hashlib.sha256(data).hexdigest()


def _reverse_bits(value):
    """Independent full-64 bit-list reversal, never a Long.reverse call.

    Reads the input bit list least-significant first, then folds it back
    most-significant first: bit i of the input becomes bit 63 - i.
    """
    result = 0
    for index in range(64):
        result = (result << 1) | ((value >> index) & 1)
    return result & MASK64


def _fixture(test):
    path = ROOT / FIXTURE
    test.assertTrue(path.is_file(), f"missing immutable FIRST bit-reverse-native fixture {path}")
    source = path.read_bytes()
    test.assertEqual(_sha(source), SOURCE_SHA256, "FIRST source must not change to force capture")
    text = source.decode("utf-8")
    test.assertEqual(text.count("{-# NOINLINE " + WORKER + " #-}"), 1)
    test.assertIn(f"{WORKER} :: Word# -> Word#", text)
    test.assertIn(f"{WORKER} x = {PRIMITIVE} x", text)
    test.assertIn("observe (W# bits) = show (W# (rawBitReverse bits))", text)
    test.assertNotIn(".&. 4294967295", text, "generic-Word observer must not mask low32")
    test.assertNotIn("W64#", text, "generic-Word lane is Word, not Word64")
    match = re.search(r"mapM_ \(putStrLn \. observe\)\s*(\[[^\]]+\])", text)
    test.assertIsNotNone(match, "original static input pool changed")
    probes = tuple(ast.literal_eval(match.group(1)))
    test.assertEqual(len(probes), OBSERVATION_COUNT)
    test.assertTrue(all(type(n) is int and 0 <= n <= MASK64 for n in probes))
    return path, source, probes


def _check_output(test, probes, data):
    test.assertEqual(OBSERVATION_COUNT, len(probes))
    rows = data.split(b"\n")
    if len(rows) != OBSERVATION_COUNT + 1 or rows[-1] != b"":
        raise ValueError(f"expected {OBSERVATION_COUNT} raw defined-result observations plus final LF")
    for index, (row, probe) in enumerate(zip(rows[:-1], probes)):
        if len(row) > 20 or re.fullmatch(rb"(?:0|[1-9][0-9]*)", row) is None:
            raise ValueError("not canonical unsigned defined-result bits")
        test.assertEqual(int(row), _reverse_bits(probe), f"generic bit-reverse bits {index}")
    return rows[:-1]


def _expected_code():
    def op(opcode, **fields):
        return {"op": opcode, **fields}
    # Canonical fixed-call 16-op lower: 6 prologue + lload/lreverse/lstore
    # middle + 7 terminal over the frozen v1.12 LONG reversal op.
    code = [op("label", name="entry", initialized=[0, 1]),
            op("aload", slot=1), shared._getfield(), op("ldc_int", value=0), op("laload"), op("lstore", slot=2)]
    code += [op("lload", slot=2), op("lreverse"), op("lstore", slot=4)]
    code += [op("aload", slot=1), shared._getfield(), op("ldc_int", value=0), op("lload", slot=4),
             op("lastore"), op("ldc_int", value=2), op("ireturn")]
    return code


def _physical_result(code, value):
    """Small independent physical-stack model, never an execution substitute.

    Executes the actual fixed instruction sequence with LONG slot semantics;
    the lreverse step uses the independent bit-fold reversal above, never a
    Long.reverse-against-itself oracle.
    """
    labels = {row["name"]: i for i, row in enumerate(code) if row["op"] == "label"}
    if len(labels) != 1 or len(code) != EXPECTED_LEN:
        raise ValueError("physical bounds/labels changed")
    stack, slots, output = [], {0: ("ref", "receiver"), 1: ("ref", "fiber")}, None
    pc = peak = steps = 0
    def push(kind, data):
        nonlocal peak
        stack.append((kind, data))
        peak = max(peak, sum(2 if k == "long" else 1 for k, _ in stack))
    def pop(kind):
        k, data = stack.pop()
        if k != kind:
            raise ValueError("typed operand mismatch")
        return data
    while pc < len(code):
        steps += 1
        if steps > 256:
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
        elif op == "lreverse":
            push("long", _reverse_bits(pop("long")))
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
    samples = (0, 1, 1 << 63, MASK64, 0x5555555555555555 & MASK64)
    return max(_physical_result(code, sample)[1] for sample in samples)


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
        test.assertTrue(common._same(plan.get("limits"), LIMITS))
        test.assertTrue(common._same(plan.get("reserved"), [
            {"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
            {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}]))
        test.assertTrue(common._same(plan.get("slots"), [
            {"start": 2, "cat": 2, "type": "long"}, {"start": 4, "cat": 2, "type": "long"}]))
        test.assertEqual(plan.get("regions"), [])
        test.assertEqual(plan.get("source_meta"), {})
        test.assertTrue(common._same(plan.get("code"), _expected_code()))
        test.assertEqual(len(plan["code"]), EXPECTED_LEN)
        test.assertEqual(_stack_peak_words(plan["code"]), 4)
        test.assertEqual(sum(op["op"] == "label" for op in plan["code"]), 1)
        admission = plan.get("admission")
        test.assertEqual(set(admission), shared.ADMISSION_KEYS)
        test.assertEqual(admission.get("gate"), GATE)
        worker = plan.get("worker")
        test.assertEqual(set(worker), shared.WORKER_KEYS)
        test.assertTrue(all(isinstance(worker.get(k), str) and worker[k] for k in shared.WORKER_KEYS))
        test.assertEqual((worker["unit"], worker["module"], worker["name"], worker["ns"]),
                         ("main", "Main", WORKER, "v"))
        test.assertEqual(document.get("format"), "jstg")
        test.assertEqual(document.get("version"), "2.2-draft")
        test.assertTrue(common._same(document.get("module"), {"unit": "main", "name": "Main"}))
        identity = next(e["binder"]["id"] for e in tree_helpers._top_entries(document)
                        if e["binder"]["id"].get("unit") == "main"
                        and e["binder"]["id"].get("module") == "Main"
                        and e["binder"]["id"].get("name") == WORKER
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
        test.assertEqual(len(rhs["args"]), 1, "bit-reverse worker must have exactly one formal")
        formal = rhs["args"][0]
        test.assertEqual(set(formal), {"id", "reps"}, "formal must not carry export metadata")
        test.assertTrue(common._local(formal["id"]), "formal identity must be a local")
        test.assertTrue(common._same(formal["reps"], [FORMAL_REP]))
        test.assertTrue(common._ordinal(formal["id"].get("ord")))
        test.assertTrue(common._same(rhs["type_reps"], [FORMAL_REP]))
        test.assertTrue(common._same(rhs["body"]["result_reps"], [FORMAL_REP]))
        test.assertTrue(common._same(rhs["body"]["op"], {"k": "primop", "name": PRIMITIVE}))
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
                         ("ghc-jvm-link", 2, "ghc-jvm-rts-0.4-draft"))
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
        test.assertTrue(common._same(selected[0].get("arg_reps"), [FORMAL_REP]))
        test.assertTrue(common._same(selected[0].get("result_reps"), [FORMAL_REP]))
        test.assertTrue(common._ordinal(selected[0].get("label")))
        test.assertLessEqual(selected[0]["label"], 2147483647)
        test.assertEqual("b" + str(selected[0].get("label")), method["name"])
        entry = tree_helpers._check_entry(test, archive, names, document)
        common._require_reachable(test, document, identity)
        return {"worker": worker, "identity": identity, "method": method, "entry": entry,
                "doc_sha256": _sha(doc_bytes), "plan_sha256": _sha(plan_bytes),
                "receipt_sha256": _sha(receipt_bytes), "class_sha256": _sha(class_bytes)}


REUSED_FILES = {"native_binding_driver": Path(reused.__file__),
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


def _bound_driver():
    # Reuse the original binding-adapter chain too, without changing any module.
    # Family callbacks are bound for the generic-Word case; execution helpers stay identical.
    scope = dict(reused._bound_driver.__globals__, __file__=__file__,
                 _fixture=_fixture, _check_output=_check_output, _check_receipt=_check_receipt,
                 SOURCE_SHA256=SOURCE_SHA256, _family_binding=_family_binding,
                 _assert_family_bindings=_assert_family_bindings)
    return types.FunctionType(reused._bound_driver.__code__, scope)()


class NativeWordBitReverseNativePipeline(unittest.TestCase):
    def test_Word(self):
        _bound_driver()(self)


class WordBitReverseNativeEvidenceChecks(unittest.TestCase):
    source = b"synthetic receipt source; never native evidence\n"

    def _archive(self, *, plan_change=None, document_change=None, entry_change=None,
                 receipt_change=None, link_bytes=None):
        document = tree_helpers._sample_document()
        raw = document["bindings"][0]["binds"][0]
        identity = raw["binder"]["id"]
        identity.update(unit="main", module="Main", name=WORKER, ns="v")
        formal = {"entity": "binding", "name": "x", "ns": "v", "ord": 0}
        rhs = raw["rhs"]
        rhs.update(update="reentrant", ccs="dont-care", free=[],
                   args=[{"id": formal, "reps": [FORMAL_REP]}], type_reps=[FORMAL_REP])
        rhs["body"] = {"e": "op", "op": {"k": "primop", "name": PRIMITIVE},
                       "args": [{"var": copy.deepcopy(formal)}], "result_reps": [FORMAL_REP]}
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
                "limits": dict(LIMITS),
                "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                             {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
                "slots": [{"start": 2, "cat": 2, "type": "long"}, {"start": 4, "cat": 2, "type": "long"}],
                "regions": [], "source_meta": {}, "code": _expected_code(),
                "admission": {"worker": copy.deepcopy(worker), "gate": GATE,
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
                              "arity": 1, "arg_reps": [FORMAL_REP], "result_reps": [FORMAL_REP]}]}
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

    def test_owned_first_fixture_and_independent_reversal_output(self):
        _, source, probes = _fixture(self)
        self.assertEqual(len(probes), OBSERVATION_COUNT)
        self.assertEqual(_sha(source), SOURCE_SHA256)
        data = b"".join(f"{_reverse_bits(n)}\n".encode() for n in probes)
        self.assertEqual(len(_check_output(self, probes, data)), OBSERVATION_COUNT)
        for head in (b"+5", b"05", b"-1", b"12.0", b"18446744073709551616"):
            with self.subTest(head=head), self.assertRaises((AssertionError, ValueError)):
                _check_output(self, probes, head + b"\n" + data.split(b"\n", 1)[1])
        for bad in (data[:-1], data + b"\n", data.replace(b"\n", b"\r\n")):
            with self.assertRaises(ValueError):
                _check_output(self, probes, bad)

    def test_owned_fixture_edge_pools_match_math_oracle(self):
        self.assertEqual([_reverse_bits(n) for n in
                          (0, 1, 0x8000000000000000, 0x5555555555555555, 0xaaaaaaaaaaaaaaaa,
                           0xffffffffffffffff, 0x0123456789abcdef, 0xfedcba9876543210,
                           0x8000000000000001, 0xffffffff00000000, 0x00000000ffffffff)],
                         [0, 9223372036854775808, 1, 12297829382473034410, 6148914691236517205,
                          18446744073709551615, 17848844570815808640, 597899502893742975,
                          9223372036854775809, 4294967295, 18446744069414584320])
        self.assertEqual([_reverse_bits(1 << bit) for bit in range(64)],
                         [1 << (63 - bit) for bit in range(64)])
        _, _, probes = _fixture(self)
        self.assertEqual([_reverse_bits(1 << bit) for bit in range(32)], [1 << (63 - bit) for bit in range(32)])
        self.assertEqual([_reverse_bits(n) for n in probes[:5]], [0, 18446744073709551615, 18446744069414584320,
                                                                  2147483648, 18446744071562067968])

    def test_exact_op_physical_model_against_math_oracle(self):
        _, _, probes = _fixture(self)
        code = _expected_code()
        self.assertEqual(len(code), EXPECTED_LEN)
        self.assertEqual([(i, row["name"], row["initialized"]) for i, row in enumerate(code) if row["op"] == "label"],
                         [(0, "entry", [0, 1])])
        self.assertEqual(code[6:9], [
            {"op": "lload", "slot": 2}, {"op": "lreverse"}, {"op": "lstore", "slot": 4}])
        values = probes + tuple(((1 << n) + delta) & MASK64 for n in range(64) for delta in (-1, 0, 1))
        values += (0x5555555555555555, 0xaaaaaaaaaaaaaaaa, 0x00ff00ff00ff00ff, 0xff00ff00ff00ff00)
        for value in values:
            actual, peak = _physical_result(code, value)
            self.assertEqual(actual, _reverse_bits(value), hex(value))
            self.assertEqual(peak, 4)
        self.assertEqual(_stack_peak_words(code), 4)

    def test_stable_helper_module_signature_and_fixture_identity(self):
        helper = ROOT / "native-hs/plan-word-bit-reverse-native/WordBitReverseNative.hs"
        self.assertTrue(helper.is_file(), "stable WordBitReverseNative helper missing")
        text = helper.read_text()
        self.assertIn("module WordBitReverseNative (projectWordBitReverseNativePlan) where", text)
        self.assertIn(":: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan", text)
        self.assertIn('PrimOp "bitReverse#"', text)
        self.assertIn('[AstRep "word"]', text)
        self.assertIn("OLReverse", text)
        self.assertIn("planGateV112", text)
        # The owned E2E worker/primitive/rep/plan contract matches the helper exactly.
        self.assertEqual((WORKER, PRIMITIVE, FORMAL_REP, EXPECTED_LEN, GATE),
                         ("rawBitReverse", "bitReverse#", "word", 16, "native-plan-v1.12"))
        sdk_fixture = ROOT / "native-hs/plan-word-bit-reverse-native/fixtures/word/Main.hs"
        self.assertTrue(sdk_fixture.is_file(), "stable SDK fixture missing")
        sdk_text = sdk_fixture.read_text()
        self.assertIn("rawBitReverse :: Word# -> Word#", sdk_text)
        self.assertIn("rawBitReverse value = bitReverse# value", sdk_text)

    def test_discriminating_lreverse_and_shape_mutants(self):
        # Index 7 is the fixed lreverse op; index 6 loads the input LONG slot.
        # A wrong op computes a wrong value or refuses; loading the result
        # slot instead of the input slot returns the input itself.
        code = _expected_code()
        wrong = copy.deepcopy(code)
        wrong[7] = {"op": "lshl"}
        with self.assertRaises((ValueError, KeyError)):
            _physical_result(wrong, 0x2)
        stale = copy.deepcopy(code)
        stale[12] = {"op": "lload", "slot": 2}
        self.assertNotEqual(_physical_result(stale, 0x2)[0], _reverse_bits(0x2))
        # Shape mutants fail closed (typed operand, slot, or bound refusal).
        refusals = ((0, "initialized", [0, 1, 2]), (1, "slot", 0),
                    (3, "value", 1), (5, "slot", 4), (6, "slot", 8), (7, "op", "lshl"))
        for index, key, value in refusals + ((11, "value", 1),):
            mutant = copy.deepcopy(code)
            mutant[index][key] = value
            with self.subTest(index=index), self.assertRaises((ValueError, KeyError)):
                _physical_result(mutant, 0 if index == 0 else 1)

    def test_positive_receipt_is_synthetic_not_capture(self):
        result = _check_receipt(self, self._archive(), self.source)
        self.assertEqual(result["worker"]["name"], WORKER)
        self.assertEqual(result["method"], {"owner": "hs/main/Main", "name": "b7"})
        self.assertTrue(result["entry"]["entry_reachable_runMainIO"])

    def test_rehashed_gate_plan_bank_initialized_and_typed_refusals(self):
        changes = [lambda p: p["code"][7].update(op="lshl"),
                   lambda p: p["code"][0].update(initialized=[0, 1, 2]),
                   lambda p: p["code"][1].update(slot=0),
                   lambda p: p["code"][3].update(value=False),
                   lambda p: p.update(plan_schema=True),
                   lambda p: p["limits"].update(max_instructions=96),
                   lambda p: p["slots"][1].update(start=8),
                   lambda p: p["method"].update(name="b07"),
                   lambda p: p["method"].update(owner="hs/main/Other"),
                   lambda p: p["admission"]["worker"].update(name="other")]
        for gate in ("native-plan-v1", "native-plan-v1.1", "native-plan-v1.11",
                     "native-plan-v1.13", "native-plan-v1.2", "native-plan-v1.4", "native-plan-vfuture"):
            changes.append(lambda p, gate=gate: p["admission"].update(gate=gate))
        for change in changes:
            with self.subTest(change=change), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, self._archive(plan_change=change), self.source)

    def test_rehashed_full_identity_shape_and_adjacent_op_refusals(self):
        adjacent = ("bitReverse32#", "bitReverse64#", "bitReverse8#", "bitReverse16#",
                    "byteSwap#", "not#")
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
        for name in adjacent:
            changes.append(lambda d, name=name: rhs(d)["body"]["op"].update(name=name))
        for change in changes:
            with self.subTest(change=change), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, self._archive(document_change=change), self.source)

    def test_original_driver_and_adapter_identity_and_bound_bytes(self):
        driver = _bound_driver()
        self.assertIs(driver.__code__, runtime._run_case.__code__)
        bound = driver.__globals__["common"]
        for name in ("_run_compiler", "_run_native_oracle", "_limited", "demo", "jvm_sandbox", "plan_mvp"):
            self.assertIs(getattr(bound, name), getattr(common, name))
        for name in ("demo", "shared", "plan_mvp", "jvm_sandbox"):
            self.assertIs(driver.__globals__[name], runtime._run_case.__globals__[name])
        self.assertEqual(driver.__globals__["SOURCE_SHA256"], SOURCE_SHA256)
        for name in ("_fixture", "_check_output", "_check_receipt"):
            self.assertIsNot(driver.__globals__[name], getattr(reused, name))
        self.assertIs(bound.shared._file_binding, _family_binding)
        self.assertIs(bound.shared._assert_file_bindings, _assert_family_bindings)
        self.assertEqual((runtime.COMPILE_TIMEOUT, common.demo.RUN_TIMEOUT), (300, 120))
        binding = _family_binding(Path(__file__))
        self.assertEqual(binding["reused_sources"], {name: shared._file_binding(p) for name, p in REUSED_FILES.items()})
        _assert_family_bindings(self, {"test": binding})
        for name in REUSED_FILES:
            changed = copy.deepcopy(binding)
            changed["reused_sources"][name]["sha256"] = "0" * 64
            with self.subTest(name=name), self.assertRaises(AssertionError):
                _assert_family_bindings(self, {"test": changed})

    def test_all_live_transitive_helpers_are_bound(self):
        # Every module whose code executes (this adapter plus the full
        # clz/clz64/clz32 driver chain) must appear in the file provenance
        # mapping, established here from the loaded modules themselves.
        live = [str(Path(module.__file__).resolve())
                for module in (reused, reused.reused, reused.reused.reused, runtime)]
        self.assertEqual(len(set(live)), 4)
        binding = _family_binding(Path(__file__))
        bound = {str(Path(entry["path"]).resolve()) for entry in binding["reused_sources"].values()}
        for path in live:
            self.assertIn(path, bound)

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
