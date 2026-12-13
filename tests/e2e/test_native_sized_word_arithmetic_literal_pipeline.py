# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Original sized-word plus/sub/times-literal pipeline acceptance (BET/UNRUN).

Inside the existing admitted resource controller, select only with a compatible
newly built installed native CLI and caller-bound compiler sandbox:
  python3 -B tests/e2e/test_native_sized_word_arithmetic_literal_pipeline.py NativeSizedWordArithmeticLiteralPipeline.test_plus_word8_literal

Missing admission/profile FAILS before children. The historical651 compiler
cannot qualify this family. Core/route strict checks and installation remain
external prerequisites, never silently built or counted by this test.

Each immutable FIRST fixture has 12 observations for a NOINLINE one-formal
Word8#, Word16#, or Word32# worker plus one same-width literal. Fresh pinned GHC -O1
compiles and runs FIRST, with an independent Python integer oracle modulo
the declared unsigned width (never the primop itself), including wrap edges.
The compatible
installed source pipeline must capture/select that exact direct worker, emit
the fixed-call 19-op v1.1 literal plan and prove actual
full-ID/ordinal/bN/class/receipt/recorded entry/runMainIO bindings. Two
standalone copied-only JAR launches must match all native bytes/status and
empty runtime stderr. Cached Hello/docs/plans, narrow fallbacks, or ordinary
fallback cannot qualify. Original source shape/auto eligibility remains BET
until capture. Word8 and Word16 fixtures cover formal-minus-literal and
literal-minus-formal for subtraction, plus literal addition and multiplication.

Reuse the unchanged Clz binding-adapter chain and original Clz16 execution
code with pure family callbacks only. Every driver file whose code executes is
byte-bound (wide adapter plus clz64/clz32/clz16 drivers); child/compiler/
oracle/sandbox/CPU/process/cleanup functions are identical. Cosmetic Clz16
temporary names remain inherited. No second pipeline or supervisor is
introduced. Pure synthetic receipts/models are not native, compiler or JVM
qualification. All actual execution remains UNRUN.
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
SPEC = importlib.util.spec_from_file_location("clz_pipeline_binding_driver_for_sized_word_arithmetic_literal",
    ROOT / "tests/e2e/test_native_word_clz_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
reused = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = reused
SPEC.loader.exec_module(reused)
runtime, common = reused.runtime, reused.common
tree_helpers, canonical, shared = reused.tree_helpers, reused.canonical, reused.shared
PLAN_PATH, RECEIPT_PATH, DOC_PATH = reused.PLAN_PATH, reused.RECEIPT_PATH, reused.DOC_PATH
MASK64 = (1 << 64) - 1


@dataclass(frozen=True)
class SizedWordLiteralCase:
    label: str
    worker: str
    primitive: str
    fixture: str
    source_sha256: str
    observation_count: int
    formal_rep: str
    result_rep: str
    literal: int
    literal_first: bool = False
    bits: int = 8

    @property
    def mask(self):
        return (1 << self.bits) - 1

    @property
    def expected_len(self):
        # Canonical fixed-call lowers: 6 prologue + middle + 7 terminal,
        # where the middle is lload/ldc_long over the formal plus the
        # literal (in source order), then lOP/ldc_long-mask/land/lstore
        # for the width-specific wrap.
        return 19

    @property
    def opcode(self):
        return {"plusWord8#": "ladd", "subWord8#": "lsub", "timesWord8#": "lmul",
                "plusWord16#": "ladd", "subWord16#": "lsub",
                "timesWord16#": "lmul", "plusWord32#": "ladd",
                "subWord32#": "lsub", "timesWord32#": "lmul"}[self.primitive]


CASES = (
    SizedWordLiteralCase("PlusWord8Literal", "rawPlusWord8Lit", "plusWord8#",
        "tests/e2e/fixtures/native-sized-word-arithmetic-literal/word8literal/Main.hs",
        "9304a24bb382b2fea60f34eeb2e8c5ac4216660afa0ca407fe21ebf01324cc88", 12, "word8", "word8", 1),
    SizedWordLiteralCase("SubWord8Literal", "rawSubWord8Lit", "subWord8#",
        "tests/e2e/fixtures/native-sized-word-arithmetic-literal/word8subliteral/Main.hs",
        "6bc4456c3fcb2e355374842c833af1dd90982e4a2481881ca49b3ff76bf84600", 12, "word8", "word8", 1),
    SizedWordLiteralCase("SubWord8LiteralRev", "rawSubWord8LitR", "subWord8#",
        "tests/e2e/fixtures/native-sized-word-arithmetic-literal/word8subliteral-rev/Main.hs",
        "f39cc28486d333e05257f7b4613146694a153773d30370e415bf4e8208b1b62a", 12, "word8", "word8", 1,
        True),
    SizedWordLiteralCase("TimesWord8Literal", "rawTimesWord8Lit", "timesWord8#",
        "tests/e2e/fixtures/native-sized-word-arithmetic-literal/word8timesliteral/Main.hs",
        "16cbe37b0ba4986c5f826cb83d48f8000ec8d463e82224a82ca20b0a5cfd2d3c", 12, "word8", "word8", 3),
    SizedWordLiteralCase("PlusWord16Literal", "rawPlusWord16Lit", "plusWord16#",
        "tests/e2e/fixtures/native-sized-word-arithmetic-literal/word16plusliteral/Main.hs",
        "245ca3e1f3f95e6854f384e5c829a635d2b093a0055f2c951bb81a9791f21c45", 12, "word16", "word16", 1, bits=16),
    SizedWordLiteralCase("SubWord16Literal", "rawSubWord16Lit", "subWord16#",
        "tests/e2e/fixtures/native-sized-word-arithmetic-literal/word16subliteral/Main.hs",
        "984a19f8341cfefb38332660c10d68110ce217272481354df3cb45c7a1bbd3b0", 12, "word16", "word16", 1, bits=16),
    SizedWordLiteralCase("SubWord16LiteralRev", "rawSubWord16LitR", "subWord16#",
        "tests/e2e/fixtures/native-sized-word-arithmetic-literal/word16subliteral-rev/Main.hs",
        "002d0128c6d92015f8a4f930aff1481a331032e0ce2395913a98abbadf061a92", 12, "word16", "word16", 1, True, bits=16),
    SizedWordLiteralCase("TimesWord16Literal", "rawTimesWord16Lit", "timesWord16#",
        "tests/e2e/fixtures/native-sized-word-arithmetic-literal/word16timesliteral/Main.hs",
        "9b6cd1990a89a6fddfe4eff06f62fe1eab27267d17802b91f60d560314221292", 12, "word16", "word16", 3, bits=16),
    SizedWordLiteralCase("PlusWord32Literal", "rawPlusWord32Lit", "plusWord32#",
        "tests/e2e/fixtures/native-sized-word-arithmetic-literal/word32plusliteral/Main.hs",
        "f1ee677bda40d5f600ab89b2e1ae7e4a11b0daae64d1c7fd603a4de7e0bf0b27", 12, "word32", "word32", 1, bits=32),
    SizedWordLiteralCase("SubWord32Literal", "rawSubWord32Lit", "subWord32#",
        "tests/e2e/fixtures/native-sized-word-arithmetic-literal/word32subliteral/Main.hs",
        "1478e6e1e597e650a7332f0044be125a1c5fe00501d64a8fd04671d6d8c905d8", 12, "word32", "word32", 1, bits=32),
    SizedWordLiteralCase("SubWord32LiteralRev", "rawSubWord32LitR", "subWord32#",
        "tests/e2e/fixtures/native-sized-word-arithmetic-literal/word32subliteral-rev/Main.hs",
        "655e692643962517ad2c9674a306dcea9176f777a158436742fd258ad13addd3", 12, "word32", "word32", 1, True, bits=32),
    SizedWordLiteralCase("TimesWord32Literal", "rawTimesWord32Lit", "timesWord32#",
        "tests/e2e/fixtures/native-sized-word-arithmetic-literal/word32timesliteral/Main.hs",
        "e3c311e9f1262dfdb830cdfafe1bb742acd490b10824d9d5098dd7f9cdcf30da", 12, "word32", "word32", 3, bits=32),
    )

GATE = "native-plan-v1.1"
LIMITS = {"max_slots": 16, "max_instructions": 64, "max_labels": 16}


def _sha(data):
    return hashlib.sha256(data).hexdigest()


def _apply(primitive, value, literal, bits=8):
    """Independent unsigned-wrap oracle: Python integers modulo 2**bits."""
    left, right = int(value), int(literal)
    mask = (1 << bits) - 1
    return {"plusWord8#": left + right, "subWord8#": left - right,
            "timesWord8#": left * right, "plusWord16#": left + right,
            "subWord16#": left - right, "timesWord16#": left * right,
            "plusWord32#": left + right, "subWord32#": left - right,
            "timesWord32#": left * right}[primitive] & mask


def _apply_case(case, value):
    """Source-order oracle: literal-first subtraction computes literal-minus-formal."""
    if case.literal_first:
        return _apply(case.primitive, case.literal, value, case.bits)
    return _apply(case.primitive, value, case.literal, case.bits)


def _add(value, literal):
    """Independent byte-wrap oracle: native-width Python ints mod 256, never plusWord8# itself."""
    return _apply("plusWord8#", value, literal)


def _fixture(test, case):
    path = ROOT / case.fixture
    test.assertTrue(path.is_file(), f"missing immutable FIRST sized-word-literal fixture {path}")
    source = path.read_bytes()
    test.assertEqual(_sha(source), case.source_sha256, "FIRST source must not change to force capture")
    text = source.decode("utf-8")
    test.assertEqual(text.count("{-# NOINLINE " + case.worker + " #-}"), 1)
    test.assertIn(f"{case.worker} :: Word{case.bits}# -> Word{case.bits}#", text)
    suffix = f"Word{case.bits}"
    if case.literal_first:
        test.assertIn(f"{case.worker} x = {case.primitive} {case.literal}#{suffix} x", text)
    else:
        test.assertIn(f"{case.worker} x = {case.primitive} x {case.literal}#{suffix}", text)
    test.assertIn(f"import GHC.Exts (Word{case.bits}#, {case.primitive})", text)
    match = re.search(r"inputs\s*=\s*(\[[^\]]+\])", text)
    test.assertIsNotNone(match, "original static edge input pool changed")
    probes = tuple(ast.literal_eval(match.group(1)))
    test.assertEqual(len(probes), case.observation_count)
    test.assertTrue(all(type(n) is int and 0 <= n <= case.mask for n in probes))
    return path, source, probes


def _check_output(test, case, probes, data):
    test.assertEqual(case.observation_count, len(probes))
    rows = data.split(b"\n")
    if len(rows) != case.observation_count + 1 or rows[-1] != b"":
        raise ValueError(f"expected {case.observation_count} raw byte observations plus final LF")
    for index, (row, probe) in enumerate(zip(rows[:-1], probes)):
        if re.fullmatch(rb"(?:0|[1-9][0-9]*)", row) is None:
            raise ValueError("not a canonical ordinal observation")
        test.assertEqual(int(row), _apply_case(case, probe), f"sized-word literal bits {index}")
    return rows[:-1]


def _expected_code(case):
    def op(opcode, **fields):
        return {"op": opcode, **fields}
    loads = ([op("lload", slot=2), op("ldc_long", value=str(case.literal))] if not case.literal_first
             else [op("ldc_long", value=str(case.literal)), op("lload", slot=2)])
    return ([op("label", name="entry", initialized=[0, 1]),
            op("aload", slot=1), shared._getfield(), op("ldc_int", value=0), op("laload"), op("lstore", slot=2)]
            + loads + [op(case.opcode),
            op("ldc_long", value=str(case.mask)), op("land"), op("lstore", slot=4),
            op("aload", slot=1), shared._getfield(), op("ldc_int", value=0), op("lload", slot=4),
            op("lastore"), op("ldc_int", value=2), op("ireturn")])


def _physical_result(code, value, literal=1):
    """Small independent physical-stack model, never an execution substitute.

    Executes the actual fixed instruction sequence with LONG slot semantics;
    the word lane carries the Word8# input and the result lane carries
    (input OP literal) mod 256 in source order, never a primop-against-itself
    oracle.
    """
    labels = {row["name"]: i for i, row in enumerate(code) if row["op"] == "label"}
    if len(labels) != 1 or len(code) != 19:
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
    def jump(target):
        dest = labels[target]
        if dest <= pc or stack:
            raise ValueError("backward branch or nonempty branch stack")
        return dest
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
        elif op in ("ladd", "lsub", "lmul", "land"):
            right, left = pop("long"), pop("long")
            push("long", {"ladd": lambda: left + right, "lsub": lambda: left - right,
                          "lmul": lambda: left * right, "land": lambda: left & right}[op]() & MASK64)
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
    samples = (0, 1, 127, 128, 254, 255)
    return max(_physical_result(code, sample, case.literal)[1] for sample in samples)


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
            {"start": 2, "cat": 2, "type": "long"}, {"start": 4, "cat": 2, "type": "long"}]))
        test.assertEqual(plan.get("regions"), [])
        test.assertEqual(plan.get("source_meta"), {})
        test.assertTrue(common._same(plan.get("code"), _expected_code(case)))
        test.assertEqual(len(plan["code"]), case.expected_len)
        test.assertEqual(_stack_peak_words(plan["code"], case), 4)
        test.assertEqual(sum(op["op"] == "label" for op in plan["code"]), 1)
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
        test.assertEqual(len(rhs["args"]), 1, f"{case.primitive}-literal worker must have exactly one formal")
        formal = rhs["args"][0]
        test.assertEqual(set(formal), {"id", "reps"}, "formal must not carry export metadata")
        test.assertTrue(common._local(formal["id"]), "formal identity must be a local")
        test.assertTrue(common._same(formal["reps"], [case.formal_rep]))
        test.assertTrue(common._ordinal(formal["id"].get("ord")))
        test.assertTrue(common._same(rhs["type_reps"], [case.result_rep]))
        test.assertTrue(common._same(rhs["body"]["result_reps"], [case.result_rep]))
        test.assertTrue(common._same(rhs["body"]["op"], {"k": "primop", "name": case.primitive}))
        literal_node = {"lit": {"l": "number", "type": case.formal_rep, "value": str(case.literal)}}
        expected_args = ([{"var": formal["id"]}, literal_node] if not case.literal_first
                         else [literal_node, {"var": formal["id"]}])
        test.assertTrue(common._same(rhs["body"]["args"], expected_args))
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
        test.assertTrue(common._same(selected[0].get("arg_reps"), [case.formal_rep]))
        test.assertTrue(common._same(selected[0].get("result_reps"), [case.result_rep]))
        test.assertTrue(common._ordinal(selected[0].get("label")))
        test.assertLessEqual(selected[0]["label"], 2147483647)
        test.assertEqual("b" + str(selected[0].get("label")), method["name"])
        entry = tree_helpers._check_entry(test, archive, names, document)
        common._require_reachable(test, document, identity)
        return {"worker": worker, "identity": identity, "method": method, "entry": entry,
                "doc_sha256": _sha(doc_bytes), "plan_sha256": _sha(plan_bytes),
                "receipt_sha256": _sha(receipt_bytes), "class_sha256": _sha(class_bytes)}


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
    # Reuse the original binding-adapter chain too, without changing any module.
    # Family callbacks are bound per sized-word-literal case; execution helpers stay identical.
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


class NativeSizedWordArithmeticLiteralPipeline(unittest.TestCase):
    def test_plus_word8_literal(self):
        _bound_driver(CASES[0])(self)

    def test_sub_word8_literal(self):
        _bound_driver(CASES[1])(self)

    def test_sub_word8_literal_rev(self):
        _bound_driver(CASES[2])(self)

    def test_times_word8_literal(self):
        _bound_driver(CASES[3])(self)

    def test_plus_word16_literal(self):
        _bound_driver(CASES[4])(self)

    def test_sub_word16_literal(self):
        _bound_driver(CASES[5])(self)

    def test_sub_word16_literal_rev(self):
        _bound_driver(CASES[6])(self)

    def test_times_word16_literal(self):
        _bound_driver(CASES[7])(self)

    def test_plus_word32_literal(self):
        _bound_driver(CASES[8])(self)

    def test_sub_word32_literal(self):
        _bound_driver(CASES[9])(self)

    def test_sub_word32_literal_rev(self):
        _bound_driver(CASES[10])(self)

    def test_times_word32_literal(self):
        _bound_driver(CASES[11])(self)


class SizedWordArithmeticLiteralEvidenceChecks(unittest.TestCase):
    source = b"synthetic receipt source; never native evidence\n"

    def _archive(self, case, *, plan_change=None, document_change=None, entry_change=None,
                 receipt_change=None, link_bytes=None):
        document = tree_helpers._sample_document()
        raw = document["bindings"][0]["binds"][0]
        identity = raw["binder"]["id"]
        identity.update(unit="main", module="Main", name=case.worker, ns="v")
        formal = {"entity": "binding", "name": "x", "ns": "v", "ord": 0}
        rhs = raw["rhs"]
        rhs.update(update="reentrant", ccs="dont-care", free=[],
                   args=[{"id": formal, "reps": [case.formal_rep]}], type_reps=[case.result_rep])
        literal_arg = {"lit": {"l": "number", "type": case.formal_rep,
                                     "value": str(case.literal)}}
        body_args = ([{"var": copy.deepcopy(formal)}, literal_arg] if not case.literal_first
                     else [literal_arg, {"var": copy.deepcopy(formal)}])
        rhs["body"] = {"e": "op", "op": {"k": "primop", "name": case.primitive},
                       "args": body_args,
                       "result_reps": [case.result_rep]}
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
                "regions": [], "source_meta": {}, "code": _expected_code(case),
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
                              "arity": 1, "arg_reps": [case.formal_rep], "result_reps": [case.result_rep]}]}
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

    def test_owned_first_fixtures_and_independent_width_wrap_output(self):
        for case in CASES:
            with self.subTest(case=case.label):
                _, source, probes = _fixture(self, case)
                self.assertEqual(len(probes), case.observation_count)
                self.assertEqual(_sha(source), case.source_sha256)
                data = b"".join(f"{_apply_case(case, n)}\n".encode() for n in probes)
                self.assertEqual(len(_check_output(self, case, probes, data)), case.observation_count)
                for head in (b"+1", b"01", b"-1", b"1.0", str(case.mask + 1).encode()):
                    with self.subTest(head=head), self.assertRaises((AssertionError, ValueError)):
                        _check_output(self, case, probes, head + b"\n" + data.split(b"\n", 1)[1])
                for bad in (data[:-1], data + b"\n", data.replace(b"\n", b"\r\n")):
                    with self.assertRaises(ValueError):
                        _check_output(self, case, probes, bad)

    def test_owned_fixture_edge_pools_match_oracle(self):
        case = CASES[0]
        self.assertEqual([_add(n, case.literal) for n in
                          (0, 1, 2, 3, 7, 63, 127, 128, 129, 200, 254, 255)],
                         [1, 2, 3, 4, 8, 64, 128, 129, 130, 201, 255, 0])
        _, _, probes = _fixture(self, case)
        self.assertEqual([_add(n, case.literal) for n in probes[:5]], [1, 2, 3, 4, 8])
        self.assertIn(0, probes)
        self.assertIn(255, probes)
        # The oracle is native-width independent: unbounded Python ints mod
        # 256, so wrap and high inputs agree regardless of JVM word width.
        self.assertEqual(_add(255, case.literal), 0)
        self.assertEqual(_add(256, case.literal), _add(0, case.literal))
        self.assertEqual(_add(0, case.literal), 1)
        # Sub/times wrap edges in both operand orders: 0-1 and 0-255 borrow,
        # 255*255 and 16*16 multiply wraps, 0*255 stays zero.
        sub, rev, times = CASES[1], CASES[2], CASES[3]
        self.assertEqual([_apply_case(sub, n) for n in (0, 1, 255)], [255, 0, 254])
        self.assertEqual([_apply_case(rev, n) for n in (0, 1, 255)], [1, 0, 2])
        self.assertEqual([_apply_case(times, n) for n in (0, 1, 255, 16)],
                         [0, 3, 253, 48])
        self.assertEqual(_apply_case(times, 255), (255 * 3) % 256)
        self.assertEqual(_apply_case(sub, 256), _apply_case(sub, 0))
        self.assertEqual(_apply_case(times, 256), _apply_case(times, 0))
        # Word16 modulo-65536 oracle includes both high-bit boundaries and wrap.
        for case in CASES[4:]:
            _, _, probes = _fixture(self, case)
            self.assertEqual(len(probes), 12)
            self.assertIn(0, probes)
            self.assertIn(case.mask, probes)
            expected = case.literal - case.mask if case.literal_first else {
                "plus": case.mask + case.literal,
                "sub": case.mask - case.literal,
                "times": case.mask * case.literal,
            }["times" if "times" in case.label.lower() else
              "sub" if "sub" in case.label.lower() else "plus"]
            self.assertEqual(_apply_case(case, case.mask), expected & case.mask)
            self.assertEqual(_apply_case(case, case.mask + 1), _apply_case(case, 0))
        self.assertEqual([_apply_case(CASES[5], n) for n in (0, 1, 65535)], [65535, 0, 65534])
        self.assertEqual([_apply_case(CASES[6], n) for n in (0, 1, 65535)], [1, 0, 2])
        self.assertEqual([_apply_case(CASES[7], n) for n in (0, 1, 65535)], [0, 3, 65533])
        self.assertEqual([_apply_case(CASES[9], n) for n in (0, 1, 4294967295)],
                         [4294967295, 0, 4294967294])
        self.assertEqual([_apply_case(CASES[10], n) for n in (0, 1, 4294967295)],
                         [1, 0, 2])
        self.assertEqual([_apply_case(CASES[11], n) for n in (0, 1, 4294967295)],
                         [0, 3, 4294967293])

    def test_exact_op_physical_model_against_oracle(self):
        for case in CASES:
            with self.subTest(case=case.label):
                _, _, probes = _fixture(self, case)
                code = _expected_code(case)
                self.assertEqual(len(code), case.expected_len)
                self.assertEqual([(i, row["name"], row["initialized"]) for i, row in enumerate(code) if row["op"] == "label"],
                                 [(0, "entry", [0, 1])])
                if case.literal_first:
                    self.assertEqual(code[6:9], [{"op": "ldc_long", "value": str(case.literal)},
                                                 {"op": "lload", "slot": 2},
                                                 {"op": case.opcode}])
                else:
                    self.assertEqual(code[6:9], [{"op": "lload", "slot": 2},
                                                 {"op": "ldc_long", "value": str(case.literal)},
                                                 {"op": case.opcode}])
                self.assertEqual(code[9:12], [{"op": "ldc_long", "value": str(case.mask)},
                                              {"op": "land"}, {"op": "lstore", "slot": 4}])
                values = tuple(probes) + (0, 1, 127, 128, 254, 255, 256,
                    0xFFFF, 0xFFFFFFFF, case.mask + 1)
                for value in values:
                    actual, peak = _physical_result(code, value, case.literal)
                    narrowed = value & case.mask
                    self.assertEqual(actual, _apply_case(case, narrowed), hex(value))
                    self.assertEqual(peak, 4)
                self.assertEqual(_stack_peak_words(code, case), 4)

    def test_discriminating_copy_mutants_fail_closed(self):
        # Witnesses below are machine-checked: loading the input LONG slot
        # instead of the result slot still observes the raw input byte, while
        # every other single-field mutant refuses in the typed model instead
        # of computing a wrong value silently. Index 15 loads the result LONG
        # slot; index 6 loads the input LONG slot.
        case = CASES[0]
        code = _expected_code(case)
        code[15]["slot"] = 2
        actual, _ = _physical_result(code, 5, case.literal)
        self.assertEqual(actual, 5)
        for index, key, value in ((0, "initialized", [0, 1, 2]), (1, "slot", 0),
                                 (3, "value", 1), (4, "op", "ladd"), (5, "slot", 8),
                                 (6, "slot", 8), (7, "op", "ldc_int"), (8, "op", "ldiv"),
                                 (9, "op", "ldc_int"), (10, "op", "laload"), (11, "slot", 8),
                                 (15, "slot", 8), (16, "op", "laload"), (14, "value", 1)):
            mutant = _expected_code(case)
            mutant[index][key] = value
            with self.subTest(index=index), self.assertRaises((ValueError, KeyError)):
                _physical_result(mutant, 5, case.literal)
        terminal_base = case.expected_len - 7
        for index, key, value in ((terminal_base + 2, "value", 1),):
            mutant = _expected_code(case)
            mutant[index][key] = value
            with self.subTest(index=index), self.assertRaises((ValueError, KeyError)):
                _physical_result(mutant, 5, case.literal)
        wide = CASES[8]
        wide_code = _expected_code(wide)
        wide_code[9]["value"] = "65535"
        wrong_mask, _ = _physical_result(wide_code, 0xFFFFFFFE, wide.literal)
        self.assertEqual(wrong_mask, 65535)
        self.assertEqual(_apply_case(wide, 0xFFFFFFFE), 0xFFFFFFFF)

    def test_positive_receipt_is_synthetic_not_capture(self):
        for case in CASES:
            with self.subTest(case=case.label):
                result = _check_receipt(self, case, self._archive(case), self.source)
                self.assertEqual(result["worker"]["name"], case.worker)
                self.assertEqual(result["method"], {"owner": "hs/main/Main", "name": "b7"})
                self.assertTrue(result["entry"]["entry_reachable_runMainIO"])

    def test_rehashed_gate_plan_bank_initialized_and_typed_refusals(self):
        for case in CASES:
            with self.subTest(case=case.label):
                changes = ([lambda p: p["code"][15].update(slot=8),
                           lambda p: p["code"][6].update(slot=8)] +
                           [lambda p: p["code"][0].update(initialized=[0, 1, 2]),
                           lambda p: p["code"][1].update(slot=0),
                           lambda p: p["code"][3].update(value=1),
                           lambda p: p["code"][7].update(value="2"),
                           lambda p: p["code"][9].update(value="127"),
                           lambda p: p.update(plan_schema=True),
                           lambda p: p["limits"].update(max_instructions=96),
                           lambda p: p["slots"][1].update(start=8),
                           lambda p: p["method"].update(name="b07"),
                           lambda p: p["method"].update(owner="hs/main/Other"),
                           lambda p: p["admission"]["worker"].update(name="other")])
                for gate in ("native-plan-v1", "native-plan-v1.11", "native-plan-v1.12",
                             "native-plan-v1.13", "native-plan-v1.2", "native-plan-v1.4", "native-plan-vfuture"):
                    changes.append(lambda p, gate=gate: p["admission"].update(gate=gate))
                for change in changes:
                    with self.subTest(change=change), self.assertRaises((AssertionError, ValueError)):
                        _check_receipt(self, case, self._archive(case, plan_change=change), self.source)

    def test_rehashed_full_identity_shape_and_adjacent_op_refusals(self):
        adjacent = ("subWord8#", "timesWord8#", "plusWord8#",
                    "plusWord16#", "subWord16#", "timesWord16#",
                    "plusWord32#", "subWord32#", "timesWord32#",
                    "plusWord8", "plusWord#", "+#", "-#",
                    "ltWord8#", "eqWord8#", "word2Int#", "int2Word#", "narrow8Word#",
                    "narrow16Word#", "narrow32Word#", "wordToWord8#", "wordToWord16#",
                    "wordToWord32#", "notWord8#", "and#")
        for case in CASES:
            with self.subTest(case=case.label):
                # The case's own primop is admitted; every other name must refuse.
                refused_ops = tuple(name for name in adjacent if name != case.primitive)
                def rhs(doc):
                    return doc["bindings"][0]["binds"][0]["rhs"]
                changes = [lambda d: rhs(d)["args"][0].update(reps=["int"]),
                           lambda d: rhs(d).update(type_reps=["word"]),
                           lambda d: rhs(d)["body"].update(result_reps=["word"]),
                           lambda d: rhs(d)["args"].append(copy.deepcopy(rhs(d)["args"][0])),
                           lambda d: rhs(d)["args"][0].update(exported=False),
                           lambda d: rhs(d)["args"][0]["id"].update(unit="main", module="Main"),
                           lambda d: rhs(d)["args"][0]["id"].update(ord=True),
                           lambda d: rhs(d).update(dead_end=False), lambda d: rhs(d).update(update="updatable"),
                           lambda d: rhs(d).update(ccs="caf"),
                           lambda d: rhs(d).update(free=[rhs(d)["args"][0]["id"]]),
                           lambda d: rhs(d)["body"].update(context={}),
                           lambda d: [a["var"].update(ord=1)
                                      for a in rhs(d)["body"]["args"] if "var" in a],
                           lambda d: rhs(d)["body"]["args"][1].update(
                               lit={"l": "number", "type": "word8", "value": "256"}),
                           lambda d: d["bindings"][0]["binds"][0]["binder"].update(reps=["word"]),
                           lambda d: d["bindings"][0]["binds"][0]["binder"].pop("exported"),
                           lambda d: d.update(version="2.1"), lambda d: d["module"].update(name="Other")]
                for name in refused_ops:
                    changes.append(lambda d, name=name: rhs(d)["body"]["op"].update(name=name))
                for change in changes:
                    with self.subTest(change=change), self.assertRaises((AssertionError, ValueError)):
                        _check_receipt(self, case, self._archive(case, document_change=change), self.source)

    def test_all_top_short_key_collisions_even_string_or_other_ordinal_refuse(self):
        for case in CASES:
            with self.subTest(case=case.label):
                def append_duplicate(doc, string):
                    entry = copy.deepcopy(doc["bindings"][0]["binds"][0])
                    entry["binder"]["id"]["ord"] = 9
                    entry["rhs"]["body"]["op"]["name"] = "plusWord#"
                    if string:
                        doc["bindings"].append({"kind": "string", "binder": entry["binder"], "bytes": "00"})
                    else:
                        doc["bindings"].append({"kind": "bind", "rec": False, "binds": [entry]})
                for string in (False, True):
                    with self.subTest(string=string), self.assertRaises(AssertionError):
                        _check_receipt(self, case, self._archive(
                            case, document_change=lambda d: append_duplicate(d, string)), self.source)

    def test_hash_entry_link_and_launcher_refusals(self):
        case = CASES[0]
        with self.assertRaises(AssertionError):
            _check_receipt(self, case, self._archive(case, entry_change=lambda e: e.update(io=False)), self.source)
        for key in ("source_sha256", "plan_sha256", "class_sha256"):
            with self.subTest(key=key), self.assertRaises(AssertionError):
                _check_receipt(self, case, self._archive(case, receipt_change=lambda r: r.update({key: "0" * 64})),
                               self.source)
        with self.assertRaises(AssertionError):
            _check_receipt(self, case, self._archive(case, receipt_change=lambda r: r.update(plan_receipt_schema=True)),
                           self.source)
        with zipfile.ZipFile(self._archive(case)) as archive:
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
                _check_receipt(self, case, archive_of({k: v for k, v in entries.items() if k != name}), self.source)
        with self.assertRaises(AssertionError):
            _check_receipt(self, case, archive_of(dict(entries, **{"META-INF/MANIFEST.MF": b"Main-Class: wrong.Main\r\n\r\n"})),
                           self.source)
        with self.assertRaises(ValueError):
            _check_receipt(self, case, self._archive(case, link_bytes=b'{"format":"ghc-jvm-link","format":"other"}'),
                           self.source)
        link = json.loads(entries["hs/main/Main.link.json"])
        for change in (lambda l: l["bindings"][0]["id"].update(ord=7.0),
                       lambda l: l["bindings"][0].update(label=8),
                       lambda l: l["bindings"][0].update(arg_reps=["int"]),
                       lambda l: l["bindings"][0].update(result_reps=["word"]),
                       lambda l: l["bindings"].append(copy.deepcopy(l["bindings"][0]))):
            mutant = copy.deepcopy(link)
            change(mutant)
            with self.subTest(change=change), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, case, self._archive(case, link_bytes=json.dumps(mutant).encode()), self.source)
        def unreachable(doc):
            doc["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = []
        with self.assertRaises(AssertionError):
            _check_receipt(self, case, self._archive(case, document_change=unreachable), self.source)

    def test_original_driver_and_adapter_identity_and_bound_bytes(self):
        case = CASES[0]
        driver = _bound_driver(case)
        self.assertIs(driver.__code__, runtime._run_case.__code__)
        bound = driver.__globals__["common"]
        for name in ("_run_compiler", "_run_native_oracle", "_limited", "demo", "jvm_sandbox", "plan_mvp"):
            self.assertIs(getattr(bound, name), getattr(common, name))
        for name in ("demo", "shared", "plan_mvp", "jvm_sandbox"):
            self.assertIs(driver.__globals__[name], runtime._run_case.__globals__[name])
        self.assertEqual(driver.__globals__["SOURCE_SHA256"], case.source_sha256)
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
        # clz64/clz32/clz16 driver chain) must appear in the file provenance
        # mapping, established here from the loaded modules themselves.
        live = [str(Path(module.__file__).resolve())
                for module in (reused, reused.reused, reused.reused.reused, runtime)]
        self.assertEqual(len(set(live)), 4)
        binding = _family_binding(Path(__file__))
        bound = {str(Path(entry["path"]).resolve()) for entry in binding["reused_sources"].values()}
        for path in live:
            self.assertIn(path, bound)

    def test_missing_admission_and_profile_fail_before_children_not_skip(self):
        for case in CASES:
            with self.subTest(case=case.label):
                with mock.patch.object(runtime.plan_mvp, "need_leased", side_effect=unittest.SkipTest("not admitted")), \
                     mock.patch.object(common.demo, "fresh_work") as fresh, mock.patch.object(common.demo, "run_child") as child:
                    with self.assertRaises(AssertionError):
                        _bound_driver(case)(self)
                    fresh.assert_not_called()
                    child.assert_not_called()
                for value in ("", "relative.sb"):
                    with mock.patch.dict(os.environ, {common.PROFILE_ENV: value}, clear=True), \
                         mock.patch.object(runtime.plan_mvp, "need_leased", return_value="/pure/no-child-cli"), \
                         mock.patch.object(common.demo, "fresh_work") as fresh, mock.patch.object(common.demo, "run_child") as child:
                        with self.subTest(value=value), self.assertRaises(AssertionError):
                            _bound_driver(case)(self)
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
            with self.subTest(key=value), self.assertRaises(AssertionError):
                exec(code, {**clean, key: value})


if __name__ == "__main__":
    unittest.main()
