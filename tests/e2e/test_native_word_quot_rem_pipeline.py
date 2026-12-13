# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Unsigned-Word quotWord#/remWord# native pipeline acceptance (BET/UNRUN).

Inside the existing admitted resource controller, select only with a compatible
newly built installed native CLI and caller-bound compiler sandbox:
  python3 -B tests/e2e/test_native_word_quot_rem_pipeline.py NativeWordQuotRemPipeline.test_WordQuot
  python3 -B tests/e2e/test_native_word_quot_rem_pipeline.py NativeWordQuotRemPipeline.test_WordRem
Missing admission/profile FAILS before children. The historical651 compiler
cannot qualify this family. Core/route strict checks and installation remain
external prerequisites, never silently built or counted by this test.

The owned FIRST fixtures are immutable: 26 nonzero-divisor observations per
lane for the original NOINLINE rawQuot :: Word# -> Word# -> Word# and
rawRem :: Word# -> Word# -> Word# workers (full Word stdout without masking,
W# observers; current 64-bit machine full-64 unsigned semantics), each with
a separate boxed divide-by-zero Catch control line. Fresh pinned GHC -O1
compiles and runs FIRST, with an independent restoring-division oracle
checking every observation (never JDK output, never stored results) plus
high-bit/maxWord/divisor-1/63-bit-boundary/reversed-operand edge pools for
BOTH quot and rem streams. The compatible installed source pipeline must
capture/select each exact direct worker, emit the fixed-call 22-op v1.13
ludiv/lurem plan and prove actual full-ID/ordinal/bN/class/receipt/recorded
entry/runMainIO bindings. Two standalone copied-only JAR launches per lane
must match all native bytes/status and empty runtime stderr. Cached
Hello/docs/plans or ordinary fallback cannot qualify. Original source
shape/auto eligibility remains BET until capture. Raw zero-divisor
(CanFail/undefined) behavior is NOT a compat claim: the pool carries no
zero divisor, the oracle refuses one, and only the boxed Catch control
pins the expected caught behavior.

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
from dataclasses import dataclass
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("clz_pipeline_binding_driver_for_quot_rem",
    ROOT / "tests/e2e/test_native_word_clz_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
reused = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = reused
SPEC.loader.exec_module(reused)
runtime, common = reused.runtime, reused.common
tree_helpers, canonical, shared = reused.tree_helpers, reused.canonical, reused.shared
PLAN_PATH, RECEIPT_PATH, DOC_PATH = reused.PLAN_PATH, reused.RECEIPT_PATH, reused.DOC_PATH
MASK64 = (1 << 64) - 1
DIVZERO_MARKER = b"divZero: caught"


@dataclass(frozen=True)
class QuotRemCase:
    label: str
    worker: str
    primitive: str
    op: str
    result_index: int
    fixture: str
    source_sha256: str
    observation_count: int
    formal_rep: str = "word"

    @property
    def expected_len(self):
        # Canonical fixed-call 22-op lower: 6-op X0 prologue + 5-op Y1
        # prologue + lload/lload/ludiv|lurem/lstore middle (4) + 7 terminal.
        return 22

    def pick(self, quot_rem):
        return quot_rem[self.result_index]


CASES = (
    QuotRemCase("WordQuot", "rawQuot", "quotWord#", "ludiv", 0,
        "native-hs/native-cli/fixtures/pipeline-accept/word-quot-rem/quot/Main.hs",
        "80420ca0ef0112cbad3ec104f765e86c44b43e1c466820ad6773f608e0c38c16", 26),
    QuotRemCase("WordRem", "rawRem", "remWord#", "lurem", 1,
        "native-hs/native-cli/fixtures/pipeline-accept/word-quot-rem/rem/Main.hs",
        "55721ecd723a6d2e21e3d5492bc740e6abeb291f6c6fa7be5139f25137b4bbd7", 26),
)

GATE = "native-plan-v1.13"
LIMITS = {"max_slots": 16, "max_instructions": 64, "max_labels": 16}


def _sha(data):
    return hashlib.sha256(data).hexdigest()


def _udivmod(value, divisor):
    """Independent unsigned restoring division, never // or % on the inputs.

    Shifts the dividend out most-significant first and subtracts the
    divisor whenever the running remainder covers it: bit 63 - k of the
    quotient is set exactly when the top k + 1 dividend bits, less what
    was already taken, still cover the divisor. A zero divisor is
    refused: raw zero-undefined behavior is NOT a compat claim.
    """
    if type(value) is not int or type(divisor) is not int:
        raise ValueError("unsigned operands must be plain integers")
    if not 0 <= value <= MASK64:
        raise ValueError("dividend outside full-64 unsigned range")
    if not 1 <= divisor <= MASK64:
        raise ValueError("raw zero-undefined divisor is not a compat claim")
    quot, rem = 0, 0
    for bit in range(63, -1, -1):
        rem = (rem << 1) | ((value >> bit) & 1)
        if rem >= divisor:
            rem -= divisor
            quot |= (1 << bit)
    assert 0 <= quot <= MASK64 and 0 <= rem < divisor
    return quot, rem


def _fixture(test, case):
    path = ROOT / case.fixture
    test.assertTrue(path.is_file(), f"missing immutable FIRST quot-rem fixture {path}")
    source = path.read_bytes()
    test.assertEqual(_sha(source), case.source_sha256, "FIRST source must not change to force capture")
    text = source.decode("utf-8")
    test.assertEqual(text.count("{-# NOINLINE " + case.worker + " #-}"), 1)
    test.assertIn(f"{case.worker} :: Word# -> Word# -> Word#", text)
    test.assertIn(f"{case.worker} x y = {case.primitive} x y", text)
    test.assertEqual(text.count("{-# NOINLINE apply #-}"), 1)
    test.assertIn(f"apply (W# x) (W# y) = W# ({case.worker} x y)", text)
    test.assertNotIn("W64#", text, "generic-Word lane is Word, not Word64")
    # The separate boxed divide-by-zero Catch control is pinned verbatim;
    # it is the only place where a zero divisor may appear.
    test.assertEqual(text.count("{-# NOINLINE boxedDivZero #-}"), 1)
    test.assertIn("boxedDivZero :: Word -> Word -> IO String", text)
    test.assertIn("evaluate (num `div` den)", text)
    test.assertIn('handler DivideByZero = return "caught"', text)
    test.assertIn("boxedDivZero 1 0", text)
    test.assertIn('putStrLn ("divZero: " ++ marker)', text)
    test.assertIn("import Control.Exception (ArithException (..), catch, evaluate)", text)
    match = re.search(r"pairs =\s*(\[[^\]]+\])", text)
    test.assertIsNotNone(match, "original static divisor-nonzero pair pool changed")
    raw = ast.literal_eval(match.group(1))
    probes = tuple((int(first), int(second)) for first, second in raw)
    test.assertEqual(len(probes), case.observation_count)
    for dividend, divisor in probes:
        test.assertTrue(type(dividend) is int and type(divisor) is int)
        test.assertTrue(0 <= dividend <= MASK64 and 1 <= divisor <= MASK64,
                        "raw zero-undefined divisor must never enter the defined-result pool")
    return path, source, probes


def _check_output(test, case, probes, data):
    test.assertEqual(case.observation_count, len(probes))
    rows = data.split(b"\n")
    if len(rows) != case.observation_count + 2 or rows[-1] != b"":
        raise ValueError(f"expected {case.observation_count} defined-result observations"
                         " plus one divZero control line plus final LF")
    test.assertEqual(rows[-2], DIVZERO_MARKER, "boxed div-by-zero Catch must report caught")
    for index, ((dividend, divisor), row) in enumerate(zip(probes, rows[:-2])):
        if len(row) > 20 or re.fullmatch(rb"(?:0|[1-9][0-9]*)", row) is None:
            raise ValueError("not canonical unsigned defined-result bits")
        test.assertEqual(int(row), case.pick(_udivmod(dividend, divisor)),
                         f"{case.label} unsigned result at pair {index}")
    return rows[:-2]


def _expected_code(case):
    def op(opcode, **fields):
        return {"op": opcode, **fields}
    # Canonical fixed-call 22-op lower: 6-op X0 prologue + 5-op Y1
    # prologue + lload/lload/ludiv|lurem/lstore middle + 7 terminal
    # over the frozen v1.13 unsigned LONG division op.
    code = [op("label", name="entry", initialized=[0, 1]),
            op("aload", slot=1), shared._getfield(), op("ldc_int", value=0), op("laload"), op("lstore", slot=2),
            op("aload", slot=1), shared._getfield(), op("ldc_int", value=1), op("laload"), op("lstore", slot=4)]
    code += [op("lload", slot=2), op("lload", slot=4), op(case.op), op("lstore", slot=6)]
    code += [op("aload", slot=1), shared._getfield(), op("ldc_int", value=0), op("lload", slot=6),
             op("lastore"), op("ldc_int", value=2), op("ireturn")]
    return code


def _physical_result(code, dividend, divisor):
    """Small independent physical-stack model, never an execution substitute.

    Executes the actual fixed instruction sequence with LONG slot semantics
    and the X0/Y1 bank order fixed: the first load reads the dividend bank
    and the second reads the divisor bank, so operand order is load-bearing
    and any bank/order tampering fails closed. The division step uses the
    independent restoring-division oracle above, never a divide-against-
    itself implementation; a zero divisor refuses instead of computing.
    """
    labels = {row["name"]: i for i, row in enumerate(code) if row["op"] == "label"}
    if len(labels) != 1 or len(code) != CASES[0].expected_len:
        raise ValueError("physical bounds/labels changed")
    stack, slots, output = [], {0: ("ref", "receiver"), 1: ("ref", "fiber")}, None
    loads = 0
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
            index = pop("int")
            if pop("ref") != "words":
                raise ValueError("wrong input bank")
            if (loads, index) != (0, 0) and (loads, index) != (1, 1):
                raise ValueError("wrong input bank/index order")
            loads += 1
            push("long", (dividend, divisor)[loads - 1] & MASK64)
        elif op == "lload":
            kind, data = slots[row["slot"]]
            if kind != "long":
                raise ValueError("long slot mismatch")
            push(kind, data)
        elif op == "lstore":
            slots[row["slot"]] = ("long", pop("long"))
        elif op in ("ludiv", "lurem"):
            divisor_, dividend_ = pop("long"), pop("long")
            quot, rem = _udivmod(dividend_, divisor_)
            push("long", quot if op == "ludiv" else rem)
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


def _stack_peak_words(code, case):
    del case
    samples = ((0, 1), (1, 1), (MASK64, 1), (1 << 63, 3),
               (0x5555555555555555, 0xaaaaaaaaaaaaaaaa))
    return max(_physical_result(code, dividend, divisor)[1] for dividend, divisor in samples)


def _check_receipt(test, case, jar, source):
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
            {"start": 2, "cat": 2, "type": "long"}, {"start": 4, "cat": 2, "type": "long"},
            {"start": 6, "cat": 2, "type": "long"}]))
        test.assertEqual(plan.get("regions"), [])
        test.assertEqual(plan.get("source_meta"), {})
        test.assertTrue(common._same(plan.get("code"), _expected_code(case)))
        test.assertEqual(len(plan["code"]), case.expected_len)
        test.assertEqual(_stack_peak_words(plan["code"], case), 4)
        test.assertEqual(sum(op["op"] == "label" for op in plan["code"]), 1)
        # The native plan receipt must carry the lane's unsigned division
        # op itself: no Java fallback and no cached-program substitution can
        # pass a native gate without it.
        test.assertEqual(sum(op["op"] == case.op for op in plan["code"]), 1)
        test.assertEqual(sum(op["op"] in ("ludiv", "lurem") for op in plan["code"]), 1)
        admission = plan.get("admission")
        test.assertEqual(set(admission), shared.ADMISSION_KEYS)
        test.assertEqual(admission.get("gate"), GATE)
        worker = plan.get("worker")
        test.assertEqual(set(worker), shared.WORKER_KEYS)
        test.assertTrue(all(isinstance(worker.get(k), str) and worker[k] for k in shared.WORKER_KEYS))
        test.assertEqual((worker["unit"], worker["module"], worker["name"], worker["ns"]),
                         ("main", "Main", case.worker, "v"))
        test.assertEqual(document.get("format"), "jstg")
        test.assertEqual(document.get("version"), "2.2-draft")
        test.assertTrue(common._same(document.get("module"), {"unit": "main", "name": "Main"}))
        identity = next(e["binder"]["id"] for e in tree_helpers._top_entries(document)
                        if e["binder"]["id"].get("unit") == "main"
                        and e["binder"]["id"].get("module") == "Main"
                        and e["binder"]["id"].get("name") == case.worker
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
        # Division is noncommutative: exactly two formals in AST operand
        # order (dividend x, then divisor y), never guessed or reordered.
        test.assertEqual(len(rhs["args"]), 2, "quot/rem worker must have exactly two formals")
        first, second = rhs["args"]
        for formal in (first, second):
            test.assertEqual(set(formal), {"id", "reps"}, "formal must not carry export metadata")
            test.assertTrue(common._local(formal["id"]), "formal identity must be a local")
            test.assertTrue(common._same(formal["reps"], [case.formal_rep]))
            test.assertTrue(common._ordinal(formal["id"].get("ord")))
        test.assertEqual([first["id"]["name"], second["id"]["name"]], ["x", "y"])
        test.assertTrue(common._same(rhs["type_reps"], [case.formal_rep]))
        test.assertTrue(common._same(rhs["body"]["result_reps"], [case.formal_rep]))
        test.assertTrue(common._same(rhs["body"]["op"], {"k": "primop", "name": case.primitive}))
        test.assertTrue(common._same(rhs["body"]["args"],
                                     [{"var": first["id"]}, {"var": second["id"]}]))
        test.assertEqual([rhs["body"]["args"][0]["var"]["name"],
                          rhs["body"]["args"][1]["var"]["name"]], ["x", "y"])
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
        test.assertEqual(selected[0].get("arity"), 2)
        test.assertTrue(common._same(selected[0].get("arg_reps"), [case.formal_rep, case.formal_rep]))
        test.assertTrue(common._same(selected[0].get("result_reps"), [case.formal_rep]))
        test.assertTrue(common._ordinal(selected[0].get("label")))
        test.assertLessEqual(selected[0]["label"], 2147483647)
        test.assertEqual("b" + str(selected[0].get("label")), method["name"])
        entry = tree_helpers._check_entry(test, archive, names, document)
        common._require_reachable(test, document, identity)
        return {"worker": worker, "identity": identity, "method": method, "entry": entry,
                "doc_sha256": _sha(doc_bytes), "plan_sha256": _sha(plan_bytes),
                "receipt_sha256": _sha(receipt_bytes), "class_sha256": _sha(class_bytes)}


REUSED_FILES = {"quot_rem_binding_driver": Path(reused.__file__),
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
    # Reuse the original binding-adapter chain too, without changing any module.
    # Family callbacks are bound per quot/rem case; execution helpers stay identical.
    def _fixture_case(test):
        return _fixture(test, case)
    def _check_output_case(test, probes, data):
        return _check_output(test, case, probes, data)
    def _check_receipt_case(test, jar, source):
        return _check_receipt(test, case, jar, source)
    scope = dict(reused._bound_driver.__globals__, __file__=__file__,
                 _fixture=_fixture_case, _check_output=_check_output_case,
                 _check_receipt=_check_receipt_case,
                 SOURCE_SHA256=case.source_sha256, _family_binding=_family_binding,
                 _assert_family_bindings=_assert_family_bindings)
    return types.FunctionType(reused._bound_driver.__code__, scope)()


class NativeWordQuotRemPipeline(unittest.TestCase):
    def test_WordQuot(self):
        _bound_driver(CASES[0])(self)

    def test_WordRem(self):
        _bound_driver(CASES[1])(self)


class WordQuotRemEvidenceChecks(unittest.TestCase):
    """Pure fixture/oracle/model controls; no compiler, native CLI, or JVM runs."""

    def test_immutable_first_fixtures_pin_hash_and_edge_pool(self):
        for case in CASES:
            _, source, probes = _fixture(self, case)
            self.assertEqual(len(probes), case.observation_count)
            self.assertEqual((probes[0], probes[1], probes[2]), ((0, 1), (1, 1), (MASK64, 1)))
            for edge in ((MASK64, MASK64), (1 << 63, 3), (7, 2), (2, 7), (100, 7), (7, 100)):
                self.assertIn(edge, probes)
            self.assertEqual(_sha(source), case.source_sha256)

    def test_independent_restoring_division_oracle_spots(self):
        spots = ((10, 3, 3, 1), (7, 2, 3, 1), (2, 7, 0, 2), (100, 7, 14, 2),
                 (0, 1, 0, 0), (1, 1, 1, 0), (MASK64, 1, MASK64, 0),
                 (MASK64, MASK64, 1, 0), (MASK64, 2, (1 << 63) - 1, 1),
                 (1 << 63, 2, 1 << 62, 0), (1 << 63, 3, 3074457345618258602, 2),
                 (0x5555555555555555, 0xaaaaaaaaaaaaaaaa, 0, 0x5555555555555555),
                 (0xaaaaaaaaaaaaaaaa, 0x5555555555555555, 2, 0))
        for dividend, divisor, quot, rem in spots:
            with self.subTest(dividend=dividend, divisor=divisor):
                self.assertEqual(_udivmod(dividend, divisor), (quot, rem))
                self.assertEqual((dividend // divisor, dividend % divisor), (quot, rem))

    def test_restoring_division_oracle_refuses_zero_undefined(self):
        for dividend, divisor in ((1, 0), (0, 0), (MASK64, 0)):
            with self.subTest(dividend=dividend, divisor=divisor), self.assertRaises(ValueError):
                _udivmod(dividend, divisor)
        for dividend, divisor in ((MASK64 + 1, 1), (-1, 1), (1, MASK64 + 1), (1.5, 1), (1, "3")):
            with self.subTest(dividend=dividend, divisor=divisor), self.assertRaises(ValueError):
                _udivmod(dividend, divisor)

    def test_expected_22op_lower_shape_and_stack_peak(self):
        for case in CASES:
            code = _expected_code(case)
            self.assertEqual(len(code), case.expected_len)
            self.assertEqual(sum(row["op"] == case.op for row in code), 1)
            self.assertEqual(sum(row["op"] in ("ludiv", "lurem") for row in code), 1)
            self.assertEqual(_stack_peak_words(code, case), 4)

    def test_physical_model_matches_oracle_and_rejects_mutants(self):
        quot, rem = _expected_code(CASES[0]), _expected_code(CASES[1])
        self.assertEqual(_physical_result(quot, 10, 3), (3, 4))
        self.assertEqual(_physical_result(rem, 10, 3), (1, 4))
        self.assertEqual(_physical_result(quot, MASK64, MASK64), (1, 4))
        self.assertEqual(_physical_result(rem, MASK64, MASK64), (0, 4))
        with self.assertRaises(ValueError):
            _physical_result(quot, 10, 0)
        swapped = copy.deepcopy(quot)
        swapped[11]["slot"], swapped[12]["slot"] = 4, 2
        self.assertNotEqual(_physical_result(swapped, 10, 3)[0], 3)
        unknown = copy.deepcopy(quot)
        unknown[3] = {"op": "ladd"}
        with self.assertRaises(ValueError):
            _physical_result(unknown, 10, 3)
        with self.assertRaises(ValueError):
            _physical_result([row for row in quot if row["op"] != "label"], 10, 3)

    def test_defined_result_output_shape_and_negative_heads(self):
        for case in CASES:
            _, _, probes = _fixture(self, case)
            rows = b"".join(f"{case.pick(_udivmod(dividend, divisor))}\n".encode()
                            for dividend, divisor in probes)
            data = rows + DIVZERO_MARKER + b"\n"
            self.assertEqual(len(_check_output(self, case, probes, data)), case.observation_count)
            with self.subTest(case=case.label), self.assertRaises(AssertionError):
                _check_output(self, case, probes, rows + b"divZero: uncaught\n")
            for bad in (data[:-1], data + b"\n"):
                with self.subTest(case=case.label, bad=bad[-8:]), self.assertRaises(ValueError):
                    _check_output(self, case, probes, bad)
            rest = data.split(b"\n", 1)[1]
            with self.subTest(case=case.label), self.assertRaises(AssertionError):
                _check_output(self, case, probes, b"1\n" + rest)
            for head in (b"+0", b"00"):
                with self.subTest(case=case.label, head=head), self.assertRaises(ValueError):
                    _check_output(self, case, probes, head + b"\n" + rest)

    def test_bound_driver_reuses_clz_chain_without_new_pipeline(self):
        for case in CASES:
            driver = _bound_driver(case)
            self.assertIs(driver.__code__, runtime._run_case.__code__)
            self.assertIsNot(driver.__globals__, reused._bound_driver.__globals__)
            self.assertEqual(driver.__globals__["__file__"], __file__)
            self.assertEqual(driver.__globals__["SOURCE_SHA256"], case.source_sha256)


if __name__ == "__main__":
    unittest.main()
