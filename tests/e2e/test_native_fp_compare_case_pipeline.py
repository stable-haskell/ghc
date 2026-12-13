# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Fresh native/JAR acceptance for the narrow v1.6 FP comparison-case lane.

Run each original source separately from tests/e2e with pinned Python -B:

  -m unittest test_native_fp_compare_case_pipeline.NativeFpCompareCasePipeline.test_Float
  -m unittest test_native_fp_compare_case_pipeline.NativeFpCompareCasePipeline.test_Double
  -m unittest test_native_fp_compare_case_pipeline.NativeFpCompareCasePipeline.test_FloatEq
  -m unittest test_native_fp_compare_case_pipeline.NativeFpCompareCasePipeline.test_DoubleEq
  -m unittest test_native_fp_compare_case_pipeline.NativeFpCompareCasePipeline.test_FloatLe
  -m unittest test_native_fp_compare_case_pipeline.NativeFpCompareCasePipeline.test_FloatGt
  -m unittest test_native_fp_compare_case_pipeline.NativeFpCompareCasePipeline.test_FloatGe
  -m unittest test_native_fp_compare_case_pipeline.NativeFpCompareCasePipeline.test_FloatNe
  -m unittest test_native_fp_compare_case_pipeline.NativeFpCompareCasePipeline.test_DoubleLe
  -m unittest test_native_fp_compare_case_pipeline.NativeFpCompareCasePipeline.test_DoubleGt
  -m unittest test_native_fp_compare_case_pipeline.NativeFpCompareCasePipeline.test_DoubleGe
  -m unittest test_native_fp_compare_case_pipeline.NativeFpCompareCasePipeline.test_DoubleNe

Each selector compiles and observes fresh pinned native GHC first, then the
installed automatic native compiler, checks its recorded v1.6 plan and
reachable runMainIO entry, and launches the JAR twice after copying it outside
the installation. NaNs, signed zeros, infinities and subnormals cover all six
supported comparison predicates. The source pins are not stored stdout oracles.
Actual GHC/JVM
qualification remains UNRUN until this case has an integrated typed route and
an admitted caller-bound environment.
"""
from __future__ import annotations

import copy
import hashlib
import importlib.util
import json
import os
import re
import shutil
import struct
import sys
import unittest
import uuid
import zipfile
from dataclasses import dataclass
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
_SPEC = importlib.util.spec_from_file_location(
    "common_fp_pipeline_for_compare_case", ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")
assert _SPEC is not None and _SPEC.loader is not None
common = importlib.util.module_from_spec(_SPEC)
sys.modules[_SPEC.name] = common
_SPEC.loader.exec_module(common)

# Reuse the maintained native/compiler/JAR/sandbox/entry/cleanup machinery.
tree, canonical, shared = common.tree_helpers, common.canonical, common.shared
demo, plan_mvp, jvm_sandbox = common.demo, common.plan_mvp, common.jvm_sandbox
PINNED_GHC, PINNED_GHC_SHA256 = common.PINNED_GHC, common.PINNED_GHC_SHA256
_limited = common._limited
_same, _identity, _local, _ordinal = common._same, common._identity, common._local, common._ordinal
_file_binding, _assert_file_bindings = common._file_binding, common._assert_file_bindings
_json, _top_entries = common._json, common._top_entries
_compiler_profile, _run_compiler = common._compiler_profile, common._run_compiler
_run_native_oracle, _require_reachable = common._run_native_oracle, common._require_reachable
PLAN_PATH, RECEIPT_PATH, DOC_PATH = shared.PLAN_PATH, shared.RECEIPT_PATH, shared.DOC_PATH
COMPILE_TIMEOUT = 300


@dataclass(frozen=True)
class CompareCase:
    label: str
    lane: str
    rep: str
    primitive: str
    worker: str
    fixture: str
    source_sha256: str
    pairs: tuple[tuple[int, int], ...]
    predicate: str = "lt"


CASES = (
    CompareCase("Float", "float", "float", "ltFloat#", "rawFloatLtCase",
        "native-hs/plan/fixtures/plan-fp-compare-case/float/Main.hs",
        "8857609969615221105265aa0811d011419d096df898ca2afe3b244c77c51694",
        ((0x00000000,0x3f800000),(0x3f800000,0x00000000),
         (0x80000000,0x00000000),(0x00000000,0x80000000),
         (0x7fc12345,0x3f800000),(0x3f800000,0x7fc12345),
         (0xff800000,0x7f800000),(0x00000001,0x00000000),
         (0xbf800000,0x00000000))),
    CompareCase("Double", "double", "double", "<##", "rawDoubleLtCase",
        "native-hs/plan/fixtures/plan-fp-compare-case/double/Main.hs",
        "ad9a283fb849ecdfd04220e5be2750bfa0c2d40e0e76933a866a66d538db22fd",
        ((0x0000000000000000,0x3ff0000000000000),(0x3ff0000000000000,0x0000000000000000),
         (0x8000000000000000,0x0000000000000000),(0x0000000000000000,0x8000000000000000),
         (0x7ff8000000000001,0x3ff0000000000000),(0x3ff0000000000000,0x7ff8000000000001),
         (0xfff0000000000000,0x7ff0000000000000),(0x0000000000000001,0x0000000000000000),
         (0xbff0000000000000,0x0000000000000000))),
    CompareCase("FloatEq", "float", "float", "eqFloat#", "rawFloatEqCase",
        "native-hs/plan/fixtures/plan-fp-compare-case/float-equality/Main.hs",
        "7cca9ce2eab46f2f3c68fbd5f384d18f7c97a69d9d2139d1b24393849a58b6a8",
        ((0x00000000,0x3f800000),(0x3f800000,0x00000000),
         (0x80000000,0x00000000),(0x00000000,0x80000000),
         (0x7fc12345,0x3f800000),(0x3f800000,0x7fc12345),
         (0xff800000,0x7f800000),(0x00000001,0x00000000),
         (0xbf800000,0x00000000),(0x7f800000,0x7f800000)), "eq"),
    CompareCase("DoubleEq", "double", "double", "==##", "rawDoubleEqCase",
        "native-hs/plan/fixtures/plan-fp-compare-case/double-equality/Main.hs",
        "b33996b626429bdd570e04a3d98bf03d7851e30954d62ae00a39c444b27caffd",
        ((0x0000000000000000,0x3ff0000000000000),(0x3ff0000000000000,0x0000000000000000),
         (0x8000000000000000,0x0000000000000000),(0x0000000000000000,0x8000000000000000),
         (0x7ff8000000000001,0x3ff0000000000000),(0x3ff0000000000000,0x7ff8000000000001),
         (0xfff0000000000000,0x7ff0000000000000),(0x0000000000000001,0x0000000000000000),
         (0xbff0000000000000,0x0000000000000000),(0x7ff0000000000000,0x7ff0000000000000)), "eq"),
    CompareCase("FloatLe", "float", "float", "leFloat#", "rawFloatLeCase",
        "native-hs/plan/fixtures/plan-fp-compare-case/float-le/Main.hs",
        "31ed0de58e2cfd9133ddd75391fa3598034da35ae87308f6f3178ca7583bd265",
        ((0x00000000,0x3f800000),(0x3f800000,0x00000000),(0x80000000,0x00000000),
         (0x00000000,0x80000000),(0x7fc12345,0x3f800000),(0x3f800000,0x7fc12345),
         (0xff800000,0x7f800000),(0x00000001,0x00000000),(0xbf800000,0x00000000),
         (0x7f800000,0x7f800000)), "le"),
    CompareCase("FloatGt", "float", "float", "gtFloat#", "rawFloatGtCase",
        "native-hs/plan/fixtures/plan-fp-compare-case/float-gt/Main.hs",
        "0d931a1f8505c750ee151f8fa92197e97c5a597f08475555c3cdc61ba55066f7",
        ((0x00000000,0x3f800000),(0x3f800000,0x00000000),(0x80000000,0x00000000),
         (0x00000000,0x80000000),(0x7fc12345,0x3f800000),(0x3f800000,0x7fc12345),
         (0xff800000,0x7f800000),(0x00000001,0x00000000),(0xbf800000,0x00000000),
         (0x7f800000,0x7f800000)), "gt"),
    CompareCase("FloatGe", "float", "float", "geFloat#", "rawFloatGeCase",
        "native-hs/plan/fixtures/plan-fp-compare-case/float-ge/Main.hs",
        "57959c5a273f290336c56d83d9a2dd9915711f4fdf7d69d49d25d2d361d283b8",
        ((0x00000000,0x3f800000),(0x3f800000,0x00000000),(0x80000000,0x00000000),
         (0x00000000,0x80000000),(0x7fc12345,0x3f800000),(0x3f800000,0x7fc12345),
         (0xff800000,0x7f800000),(0x00000001,0x00000000),(0xbf800000,0x00000000),
         (0x7f800000,0x7f800000)), "ge"),
    CompareCase("FloatNe", "float", "float", "neFloat#", "rawFloatNeCase",
        "native-hs/plan/fixtures/plan-fp-compare-case/float-ne/Main.hs",
        "31c3d370ce552218714056612bd772458373617c283301779f0c54a15b8ed444",
        ((0x00000000,0x3f800000),(0x3f800000,0x00000000),(0x80000000,0x00000000),
         (0x00000000,0x80000000),(0x7fc12345,0x3f800000),(0x3f800000,0x7fc12345),
         (0xff800000,0x7f800000),(0x00000001,0x00000000),(0xbf800000,0x00000000),
         (0x7f800000,0x7f800000)), "ne"),
    CompareCase("DoubleLe", "double", "double", "<=##", "rawDoubleLeCase",
        "native-hs/plan/fixtures/plan-fp-compare-case/double-le/Main.hs",
        "07f73e91de659010607d0375b747945ee512729454860087f35254388a560bf3",
        ((0x0000000000000000,0x3ff0000000000000),(0x3ff0000000000000,0x0000000000000000),
         (0x8000000000000000,0x0000000000000000),(0x0000000000000000,0x8000000000000000),
         (0x7ff8000000000001,0x3ff0000000000000),(0x3ff0000000000000,0x7ff8000000000001),
         (0xfff0000000000000,0x7ff0000000000000),(0x0000000000000001,0x0000000000000000),
         (0xbff0000000000000,0x0000000000000000),(0x7ff0000000000000,0x7ff0000000000000)), "le"),
    CompareCase("DoubleGt", "double", "double", ">##", "rawDoubleGtCase",
        "native-hs/plan/fixtures/plan-fp-compare-case/double-gt/Main.hs",
        "8efae3e18357c7575317ab3d18e340cf8f3bbf0b5f585ddcf0b4672f01c076c1",
        ((0x0000000000000000,0x3ff0000000000000),(0x3ff0000000000000,0x0000000000000000),
         (0x8000000000000000,0x0000000000000000),(0x0000000000000000,0x8000000000000000),
         (0x7ff8000000000001,0x3ff0000000000000),(0x3ff0000000000000,0x7ff8000000000001),
         (0xfff0000000000000,0x7ff0000000000000),(0x0000000000000001,0x0000000000000000),
         (0xbff0000000000000,0x0000000000000000),(0x7ff0000000000000,0x7ff0000000000000)), "gt"),
    CompareCase("DoubleGe", "double", "double", ">=##", "rawDoubleGeCase",
        "native-hs/plan/fixtures/plan-fp-compare-case/double-ge/Main.hs",
        "3c7a1e9fd46a4bda4010c5210ca47d7f3d7da1207b748191d3493bc3996b5a82",
        ((0x0000000000000000,0x3ff0000000000000),(0x3ff0000000000000,0x0000000000000000),
         (0x8000000000000000,0x0000000000000000),(0x0000000000000000,0x8000000000000000),
         (0x7ff8000000000001,0x3ff0000000000000),(0x3ff0000000000000,0x7ff8000000000001),
         (0xfff0000000000000,0x7ff0000000000000),(0x0000000000000001,0x0000000000000000),
         (0xbff0000000000000,0x0000000000000000),(0x7ff0000000000000,0x7ff0000000000000)), "ge"),
    CompareCase("DoubleNe", "double", "double", "/=##", "rawDoubleNeCase",
        "native-hs/plan/fixtures/plan-fp-compare-case/double-ne/Main.hs",
        "3b414dd907b9e37e27d2ee127895d5f5b9c58131d1e25774574ca147b1bf807b",
        ((0x0000000000000000,0x3ff0000000000000),(0x3ff0000000000000,0x0000000000000000),
         (0x8000000000000000,0x0000000000000000),(0x0000000000000000,0x8000000000000000),
         (0x7ff8000000000001,0x3ff0000000000000),(0x3ff0000000000000,0x7ff8000000000001),
         (0xfff0000000000000,0x7ff0000000000000),(0x0000000000000001,0x0000000000000000),
         (0xbff0000000000000,0x0000000000000000),(0x7ff0000000000000,0x7ff0000000000000)), "ne"),
)


def _sha(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def _as_float(bits: int, lane: str) -> float:
    width = 4 if lane == "float" else 8
    fmt = ">f" if lane == "float" else ">d"
    return struct.unpack(fmt, bits.to_bytes(width, "big"))[0]


def _expected_values(case: CompareCase) -> tuple[int, ...]:
    # Independent host IEEE facts supplement, never replace, the separately
    # compiled native GHC oracle; NaN is unordered, including equality.
    def compare(left: int, right: int) -> bool:
        x, y = _as_float(left, case.lane), _as_float(right, case.lane)
        return {
            "lt": lambda: x < y,
            "le": lambda: x <= y,
            "gt": lambda: x > y,
            "ge": lambda: x >= y,
            "eq": lambda: x == y,
            "ne": lambda: x != y,
        }[case.predicate]()
    return tuple(17 if compare(left, right) else 29 for left, right in case.pairs)


def _check_output(test, case: CompareCase, data: bytes) -> tuple[int, ...]:
    if len(case.pairs) == 0:
        raise ValueError("case observation table changed")
    rows = data.split(b"\n")
    if len(rows) != len(case.pairs) + 1 or rows[-1] != b"":
        raise ValueError(f"expected {len(case.pairs)} canonical Int# observations and one final LF")
    values = []
    for row in rows[:-1]:
        if re.fullmatch(rb"(?:0|[1-9][0-9]*)", row) is None:
            raise ValueError(f"non-canonical Int# observation: {row!r}")
        values.append(int(row))
    actual = tuple(values)
    test.assertEqual(actual, _expected_values(case), f"{case.label} ordered FP comparison results")
    return actual


def _fixture_source(test, case: CompareCase) -> bytes:
    path = ROOT / case.fixture
    test.assertTrue(path.is_file(), f"missing original fixture {path}; no cached substitute")
    source = path.read_bytes()
    test.assertEqual(_sha(source), case.source_sha256, "original source pin changed")
    text = source.decode("utf-8")
    if case.lane == "float":
        worker = f"{case.worker} :: Float# -> Float# -> Int#\n{case.worker} x# y# = case "
        worker += f"{case.primitive} x# y# of"
        table = "floatPairs"
    else:
        comparison = f"x# {case.primitive} y#"
        worker = (f"{case.worker} :: Double# -> Double# -> Int#\n"
                  f"{case.worker} x# y# = case {comparison} of")
        table = "doublePairs"
    test.assertIn("{-# NOINLINE " + case.worker + " #-}\n" + worker, text)
    table_text = text.split(table + " =", 1)
    test.assertEqual(len(table_text), 2)
    table_text = table_text[1].split("\n  ]", 1)[0]
    found = tuple((int(a, 16), int(b, 16)) for a, b in re.findall(
        r"\(0x([0-9a-fA-F]+),\s*0x([0-9a-fA-F]+)\)", table_text))
    test.assertEqual(found, case.pairs, "fresh fixture operands differ from the pinned edge table")
    test.assertEqual(text.count(case.worker + " x# y# = case"), 1)
    return source


def _expected_code(case: CompareCase) -> list[dict]:
    def op(opcode, **fields):
        return {"op": opcode, **fields}
    get = shared._getfield()
    code = [op("label", name="entry", initialized=[0, 1])]
    for index, slot in ((0, 2), (1, 4)):
        code += [op("aload", slot=1), get, op("ldc_int", value=index), op("laload"), op("lstore", slot=slot)]
    for slot in (2, 4):
        code.append(op("lload", slot=slot))
        if case.lane == "float":
            code += [op("l2i"), op("int_bits_to_float")]
        else:
            code.append(op("long_bits_to_double"))
    cmp = ("fcmpl" if case.lane == "float" else "dcmpl") if case.predicate in ("gt", "ge") else \
          ("fcmpg" if case.lane == "float" else "dcmpg")
    branch_target = "case_true" if case.predicate in ("lt", "le", "eq") else "case_false"
    reload_compare = []
    for slot in (2, 4):
        reload_compare.append(op("lload", slot=slot))
        if case.lane == "float":
            reload_compare += [op("l2i"), op("int_bits_to_float")]
        else:
            reload_compare.append(op("long_bits_to_double"))
    reload_compare.append(op(cmp))
    branches = {
        "lt": [op("iflt", target=branch_target)],
        "le": [op("iflt", target=branch_target)] + reload_compare + [op("ifeq", target=branch_target)],
        "gt": [op("iflt", target=branch_target)] + reload_compare + [op("ifeq", target=branch_target)],
        "ge": [op("iflt", target=branch_target)],
        "eq": [op("ifeq", target=branch_target)],
        "ne": [op("ifeq", target=branch_target)],
    }[case.predicate]
    code += [op(cmp)] + branches
    if case.predicate in ("lt", "le", "eq"):
        code += [op("ldc_long", value="29"), op("lstore", slot=6), op("goto", target="case_join"),
                 op("label", name="case_true", initialized=[0, 1, 2, 4]),
                 op("ldc_long", value="17"), op("lstore", slot=6)]
    else:
        code += [op("ldc_long", value="17"), op("lstore", slot=6), op("goto", target="case_join"),
                 op("label", name="case_false", initialized=[0, 1, 2, 4]),
                 op("ldc_long", value="29"), op("lstore", slot=6)]
    code += [op("label", name="case_join", initialized=[0, 1, 2, 4, 6]),
             op("aload", slot=1), get, op("ldc_int", value=0), op("lload", slot=6),
             op("lastore"), op("ldc_int", value=2), op("ireturn")]
    return code


def _worker_candidate(document: dict, case: CompareCase) -> dict:
    matches = []
    for entry in _top_entries(document):
        binder, rhs = entry["binder"], entry.get("rhs")
        identity = binder.get("id")
        if not isinstance(identity, dict) or identity.get("name") != case.worker:
            continue
        matches.append(entry)
    if len(matches) != 1:
        raise ValueError("expected one complete selected top-level worker")
    entry = matches[0]
    binder, rhs = entry["binder"], entry.get("rhs")
    identity = binder.get("id")
    if (set(binder) != {"id", "reps", "exported"} or not _identity(identity)
            or identity.get("unit") != "main" or identity.get("module") != "Main"
            or identity.get("ns") != "v" or binder.get("reps") != ["lifted"]
            or type(binder.get("exported")) is not bool):
        raise ValueError("selected worker full identity/representation differs")
    if (not isinstance(rhs, dict) or set(rhs) != {"kind", "update", "ccs", "free", "args", "body", "type_reps"}
            or rhs.get("kind") != "closure" or rhs.get("update") != "reentrant"
            or rhs.get("ccs") not in ("current", "dont-care") or rhs.get("free") != []
            or rhs.get("type_reps") != ["int"]):
        raise ValueError("selected worker is not the closed reentrant Int# closure")
    args = rhs.get("args")
    if not isinstance(args, list) or len(args) != 2:
        raise ValueError("selected worker must have exactly two FP formals")
    ids = []
    for formal in args:
        if (not isinstance(formal, dict) or set(formal) != {"id", "reps"}
                or formal.get("reps") != [case.rep] or not _local(formal.get("id"))):
            raise ValueError("formal identity or lane differs")
        ids.append(formal["id"])
    if _same(ids[0], ids[1]):
        raise ValueError("comparison formals must be distinct")
    body = rhs.get("body")
    case_binder = body.get("binder") if isinstance(body, dict) else None
    if (not isinstance(body, dict) or set(body) != {"e", "scrut", "binder", "alt_type", "alts"}
            or body.get("e") != "case" or not isinstance(case_binder, dict)
            or set(case_binder) != {"id", "reps"} or not _local(case_binder.get("id"))
            or case_binder.get("reps") != ["int"]
            or body.get("alt_type") != {"t": "prim", "rep": "int"}):
        raise ValueError("body is not a primitive Int# case")
    if any(_same(case_binder["id"], formal_id) for formal_id in ids):
        raise ValueError("case binder collides with a formal identity")
    scrut = body["scrut"]
    if (not isinstance(scrut, dict) or set(scrut) != {"e", "op", "args", "result_reps"}
            or scrut.get("e") != "op" or scrut.get("op") != {"k": "primop", "name": case.primitive}
            or scrut.get("result_reps") != ["int"] or not isinstance(scrut.get("args"), list)
            or len(scrut["args"]) != 2
            or not all(isinstance(arg, dict) and set(arg) == {"var"} for arg in scrut["args"])
            or not _same([arg["var"] for arg in scrut["args"]], ids)):
        raise ValueError("case scrutinee is not the exact ordered FP comparison")
    alts = body.get("alts")
    expected = (({"c": "default"}, 29), ({"c": "lit", "lit": {"l": "number", "type": "int", "value": "1"}}, 17))
    if not isinstance(alts, list) or len(alts) != 2:
        raise ValueError("case must have exactly DEFAULT and 1# alternatives")
    for alt, (con, value) in zip(alts, expected):
        if (not isinstance(alt, dict) or set(alt) != {"con", "binders", "rhs"}
                or alt.get("con") != con or alt.get("binders") != []
                or alt.get("rhs") != {"e": "lit", "lit": {"l": "number", "type": "int", "value": str(value)}}):
            raise ValueError("case alternative order, literal, or result differs")
    return identity


def _check_plan(test, plan: dict, case: CompareCase, source: bytes, doc_bytes: bytes, worker: dict):
    test.assertIsInstance(plan, dict)
    test.assertEqual(set(plan), shared.PLAN_KEYS)
    test.assertIs(type(plan.get("plan_schema")), int)
    test.assertEqual(plan.get("plan_schema"), 1)
    test.assertEqual((plan.get("profile"), plan.get("descriptor")),
                     ("mplan-blockInt-v1", "(Lghcjvm/rts/Fiber;)I"))
    test.assertTrue(_same(plan.get("limits"), {"max_slots": 16, "max_instructions": 64, "max_labels": 16}))
    test.assertTrue(_same(plan.get("reserved"), [
        {"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
        {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}]))
    test.assertTrue(_same(plan.get("slots"), [
        {"start": 2, "cat": 2, "type": "long"}, {"start": 4, "cat": 2, "type": "long"},
        {"start": 6, "cat": 2, "type": "long"}]))
    test.assertEqual(plan.get("regions"), [])
    test.assertEqual(plan.get("source_meta"), {})
    test.assertTrue(_same(plan.get("worker"), {k: worker[k] for k in shared.WORKER_KEYS}))
    test.assertEqual((plan.get("worker", {}).get("unit"), plan.get("worker", {}).get("module"),
                      plan.get("worker", {}).get("ns")), ("main", "Main", "v"))
    test.assertTrue(_same(plan.get("code"), _expected_code(case)), "exact v1.6 physical plan differs")
    test.assertEqual(len(plan["code"]), (33 if case.lane == "float" else 31)
                     + ((8 if case.lane == "float" else 6) if case.predicate in ("le", "gt") else 0))
    for site in (plan, plan.get("admission")):
        test.assertIsInstance(site, dict)
        test.assertEqual(site.get("doc_sha256"), _sha(doc_bytes))
        test.assertEqual(site.get("source_sha256"), _sha(source))
    admission = plan.get("admission")
    test.assertEqual(set(admission), shared.ADMISSION_KEYS)
    test.assertEqual(admission.get("gate"), "native-plan-v1.6")
    test.assertTrue(_same(admission.get("worker"), plan["worker"]))


def _synthetic_plan(case: CompareCase, worker: dict, source: bytes, doc_bytes: bytes) -> dict:
    selected = {key: worker[key] for key in shared.WORKER_KEYS}
    return {"plan_schema": 1, "profile": "mplan-blockInt-v1", "descriptor": "(Lghcjvm/rts/Fiber;)I",
        "worker": selected, "method": {"owner": "hs/main/Main", "name": "b0"},
        "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(source),
        "limits": {"max_slots": 16, "max_instructions": 64, "max_labels": 16},
        "reserved": [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"},
                     {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}],
        "slots": [{"start": slot, "cat": 2, "type": "long"} for slot in (2, 4, 6)],
        "regions": [], "source_meta": {}, "code": _expected_code(case),
        "admission": {"worker": copy.deepcopy(selected), "gate": "native-plan-v1.6",
                      "doc_sha256": _sha(doc_bytes), "source_sha256": _sha(source)}}


def _check_receipt(test, case: CompareCase, jar: Path, source: bytes):
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}; fallback is not v1.6 acceptance")
        receipt_bytes, plan_bytes, doc_bytes = (archive.read(RECEIPT_PATH), archive.read(PLAN_PATH), archive.read(DOC_PATH))
        receipt = _json(receipt_bytes)
        test.assertEqual(set(receipt), shared.RECEIPT_KEYS)
        test.assertIs(type(receipt.get("plan_receipt_schema")), int)
        test.assertEqual(receipt.get("plan_receipt_schema"), 1)
        test.assertEqual(receipt.get("source_sha256"), _sha(source))
        test.assertEqual(receipt.get("plan_sha256"), _sha(plan_bytes))
        plan = _json(plan_bytes)
        document = canonical.parse(doc_bytes)
        test.assertIsInstance(document, dict)
        test.assertEqual((document.get("format"), document.get("version")), ("jstg", "2.2-draft"))
        test.assertTrue(_same(document.get("module"), {"unit": "main", "name": "Main"}))
        identity = _worker_candidate(document, case)
        _check_plan(test, plan, case, source, doc_bytes, identity)
        worker = plan["worker"]
        test.assertTrue(_same(receipt.get("worker"), worker))
        top = [e for e in _top_entries(document)
               if all(_same(e["binder"]["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(top), 1, "worker identity must resolve to one complete top binding")
        method = plan.get("method")
        test.assertEqual(set(method), {"owner", "name"})
        owner, method_name = method.get("owner"), method.get("name")
        test.assertEqual(owner, "hs/main/Main")
        test.assertRegex(method_name, r"^b(?:0|[1-9][0-9]*)$")
        test.assertLessEqual(int(method_name[1:]), 2147483647)
        emitted, link_path = owner + ".class", owner + ".link.json"
        test.assertEqual(receipt.get("emitted_class"), emitted)
        for path in (emitted, link_path):
            test.assertEqual(names.count(path), 1, f"missing/duplicate selected method artifact: {path}")
        class_bytes = archive.read(emitted)
        test.assertEqual(receipt.get("class_sha256"), _sha(class_bytes))
        test.assertTrue(class_bytes.startswith(b"\xca\xfe\xba\xbe"))
        link = _json(archive.read(link_path))
        test.assertEqual((link.get("format"), link.get("version"), link.get("rts_abi")),
                         ("ghc-jvm-link", 3, "ghc-jvm-rts-0.4-draft"))
        test.assertIs(type(link.get("version")), int)
        test.assertEqual((link.get("unit"), link.get("module"), link.get("class")), ("main", "Main", owner))
        linked = [item for item in link.get("bindings", []) if isinstance(item, dict)
                  and isinstance(item.get("id"), dict)
                  and all(_same(item["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(linked), 1, "link must uniquely select the complete worker")
        binding = linked[0]
        test.assertTrue(_same(binding.get("id"), identity))
        test.assertEqual(binding.get("kind"), "function")
        test.assertNotIn("refusal", binding)
        test.assertIs(type(binding.get("arity")), int)
        test.assertEqual(binding.get("arity"), 2)
        test.assertTrue(_same(binding.get("arg_reps"), [case.rep, case.rep]))
        test.assertTrue(_same(binding.get("result_reps"), ["int"]))
        test.assertTrue(_ordinal(binding.get("label")))
        test.assertEqual("b" + str(binding["label"]), method_name)
        entry = tree._check_entry(test, archive, names, document)
        _require_reachable(test, document, identity)
        return {"worker": identity, "method": method, "doc_sha256": _sha(doc_bytes),
                "source_sha256": _sha(source), "plan_sha256": _sha(plan_bytes),
                "class_sha256": _sha(class_bytes), "receipt_sha256": _sha(receipt_bytes),
                "link_sha256": _sha(archive.read(link_path)), "case": case.label, **entry}


def _run_case(test, case: CompareCase):
    fixture = ROOT / case.fixture
    source = _fixture_source(test, case)  # Fail source/pin checks before setup/child creation.
    command = plan_mvp.need_leased(test)
    profile = _compiler_profile(test)
    test.assertTrue(Path(command).is_absolute(), "installed native CLI path must be absolute")
    cli = Path(command).resolve(strict=True)
    test.assertTrue(cli.is_file() and os.access(cli, os.X_OK))
    with cli.open("rb") as stream:
        test.assertIn(stream.read(4), (b"\xcf\xfa\xed\xfe", b"\xfe\xed\xfa\xcf", b"\x7fELF"))
    test.assertTrue(PINNED_GHC.is_file())
    test.assertEqual(_sha(PINNED_GHC.read_bytes()), PINNED_GHC_SHA256)
    jdk_record = cli.parent.parent / "libexec/ghc-jvm/jdk-home.txt"
    test.assertTrue(jdk_record.is_file(), "installed JDK resource record is missing")
    jdk_root = Path(jdk_record.read_text(encoding="utf-8").strip())
    test.assertTrue(jdk_root.is_absolute())
    java = (jdk_root / "bin/java").resolve(strict=True)
    test.assertTrue(java.is_file() and os.access(java, os.X_OK))
    log = demo.case_log(test)
    work = {name: demo.fresh_work(test, f"fp-compare-case-{case.label}-{name}-")
            for name in ("native", "installed", "copy", "native-tmp", "native-home", "java-tmp", "java-home")}
    for name in ("native", "installed"):
        (work[name] / "Main.hs").write_bytes(source)
        test.assertEqual((work[name] / "Main.hs").read_bytes(), source)
    native_env = demo.clean_env(tmpdir=work["native-tmp"], homedir=work["native-home"])
    installed_env = demo.clean_env(tmpdir=work["java-tmp"], homedir=work["java-home"])
    for env in (native_env, installed_env):
        env.pop("GHCRTS", None)
        test.assertNotIn("GHCRTS", env)
    jdk = demo.cached_jdk_home(str(java), log, installed_env)
    test.assertIsNotNone(jdk)
    assert jdk is not None
    release = jdk / "release"
    test.assertRegex(release.read_text(), r'(?m)^JAVA_VERSION="25(?:\.|\")')
    bindings = {name: _file_binding(path) for name, path in {
        "fixture": fixture, "native_source": work["native"] / "Main.hs",
        "installed_source": work["installed"] / "Main.hs", "compiler_profile": profile,
        "native_ghc": PINNED_GHC, "native_cli": cli, "java": java,
        "jdk_record": jdk_record, "jdk_release": release, "test": Path(__file__),
        "generic_helper": Path(common.__file__), "tree_helper": Path(tree.__file__),
        "canonical_helper": Path(canonical.__file__), "signed_helper": Path(shared.__file__),
        "demo_helper": Path(demo.__file__), "plan_helper": Path(plan_mvp.__file__),
        "sandbox_helper": Path(jvm_sandbox.__file__), "procgroup_helper": ROOT / "scripts/procgroup.py",
        "env_helper": ROOT / "scripts/agent_env.py", "cpu_shell": Path("/bin/sh"),
        "sandbox_exec": Path(jvm_sandbox.SANDBOX_EXEC), "probe_sleep": Path("/bin/sleep"),
    }.items()}
    native_bin, jar = work["native"] / "native", work["installed"] / "program.jar"
    copied = work["copy"] / f"{case.label}-{uuid.uuid4().hex}.jar"
    commands = {
        "native_compile": [str(PINNED_GHC), "+RTS", "-M384m", "-RTS", "-O1", "-rtsopts", "Main.hs", "-o", str(native_bin)],
        "installed_compile": [str(cli), "+RTS", "-M384m", "-RTS", "-O1", "Main.hs", "-o", str(jar)],
        "native_run": [str(native_bin), "+RTS", "-M384m", "-RTS"],
        "java_run": [str(java), "-Xmx1g", "-XX:ActiveProcessorCount=4", "-jar", str(copied)],
    }
    (log / "inputs.json").write_text(json.dumps({"files": bindings, "commands": commands,
        "case": case.label, "observations": len(case.pairs), "GHCRTS": "absent",
        "native_heap_MiB": 384, "java_heap_GiB": 1, "cpu_seconds": 60}, sort_keys=True, indent=2) + "\n")

    # Fresh pinned native GHC is always the first executable oracle.
    built = _run_compiler(test, log, "native-compile", commands["native_compile"],
        work["native"], COMPILE_TIMEOUT, native_env, profile)
    demo.retain_build(log, "native", work["native"] / "Main.hs", native_bin)
    test.assertEqual(built.returncode, 0, f"fresh pinned native GHC compile failed: {log}")
    test.assertTrue(native_bin.is_file())
    native = _run_native_oracle(test, log, commands["native_run"], native_bin, work["native-home"])
    test.assertIsNone(native.ended)
    test.assertEqual(native.status, 0)
    test.assertEqual(native.stderr, b"")
    _check_output(test, case, native.stdout)

    installed = _run_compiler(test, log, "installed-compile", commands["installed_compile"],
        work["installed"], COMPILE_TIMEOUT, installed_env, profile)
    demo.retain_build(log, "installed", work["installed"] / "Main.hs", jar)
    test.assertEqual(installed.returncode, 0, f"fresh automatic installed native compile failed: {log}")
    test.assertTrue(jar.is_file())
    attribution = _check_receipt(test, case, jar, source)
    test.assertFalse(copied.is_relative_to(cli.parent.parent))
    shutil.copy2(jar, copied)
    jar_hash = _sha(jar.read_bytes())
    test.assertEqual(_sha(copied.read_bytes()), jar_hash)
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    shared._check_process_probe(test, copied.name, work["copy"], installed_env)
    outputs = []
    for number in (1, 2):
        before_tmp, before_home = demo.snapshot_tree(work["java-tmp"]), demo.snapshot_tree(work["java-home"])
        argv = demo.sandboxed_argv(test, log, f"jar-{number}", commands["java_run"], work["copy"], installed_env)
        launched = demo.run_child(test, log, f"jar-{number}", _limited(argv), work["copy"], demo.RUN_TIMEOUT, installed_env)
        test.assertEqual(launched.returncode, 0)
        test.assertEqual(launched.stderr, b"")
        _check_output(test, case, launched.stdout)
        test.assertEqual(launched.stdout, native.stdout, "copied JAR differs from fresh native GHC")
        outputs.append(launched.stdout)
        delta = {"tmp": demo.without_jvm_admin(demo.snapshot_tree(work["java-tmp"]) - before_tmp),
                 "home": sorted(demo.snapshot_tree(work["java-home"]) - before_home)}
        test.assertEqual(delta, {"tmp": [], "home": []})
        probe_ok, pids = demo.pgrep_marker(copied.name)
        test.assertTrue(probe_ok, f"owned process marker probe failed: {pids}")
        test.assertEqual(pids, [])
        test.assertEqual(_sha(jar.read_bytes()), jar_hash)
        test.assertEqual(_sha(copied.read_bytes()), jar_hash)
    test.assertEqual(outputs[0], outputs[1])
    test.assertEqual(list(work["copy"].iterdir()), [copied])
    assets = sorted(p for p in demo.snapshot_tree(work["java-tmp"]) if Path(p).name.startswith(demo.NATIVE_DIR_STEM))
    test.assertEqual(assets, [])
    _assert_file_bindings(test, bindings)
    (log / "attribution.json").write_text(json.dumps({"case": case.label,
        "source_sha256": _sha(source), "native_stdout_sha256": _sha(native.stdout),
        "jar_stdout_sha256": [_sha(out) for out in outputs], "jar_sha256": jar_hash,
        "observations": len(case.pairs), "copied_launches": len(outputs),
        "gate": "native-plan-v1.6", "selected": attribution}, sort_keys=True, indent=2) + "\n")


class NativeFpCompareCasePipeline(unittest.TestCase):
    """One fresh source program per selector; setup failure never passes."""
    def test_Float(self):
        _run_case(self, CASES[0])

    def test_Double(self):
        _run_case(self, CASES[1])

    def test_FloatEq(self):
        _run_case(self, CASES[2])

    def test_DoubleEq(self):
        _run_case(self, CASES[3])

    def test_FloatLe(self):
        _run_case(self, CASES[4])

    def test_FloatGt(self):
        _run_case(self, CASES[5])

    def test_FloatGe(self):
        _run_case(self, CASES[6])

    def test_FloatNe(self):
        _run_case(self, CASES[7])

    def test_DoubleLe(self):
        _run_case(self, CASES[8])

    def test_DoubleGt(self):
        _run_case(self, CASES[9])

    def test_DoubleGe(self):
        _run_case(self, CASES[10])

    def test_DoubleNe(self):
        _run_case(self, CASES[11])


def _synthetic_document(case: CompareCase):
    def ident(name, ordinal, qualified=False):
        value = {"entity": "binding", "name": name, "ns": "v"}
        if qualified:
            value.update(unit="main", module="Main")
        else:
            value["ord"] = ordinal
        return value
    left, right, case_id = ident("x", 0), ident("y", 1), ident("scrut", 2)
    top = ident(case.worker, 0, True)
    return {"format": "jstg", "version": "2.2-draft", "module": {"unit": "main", "name": "Main"},
        "bindings": [{"kind": "bind", "rec": False, "binds": [{
            "binder": {"id": top, "reps": ["lifted"], "exported": True},
            "rhs": {"kind": "closure", "update": "reentrant", "ccs": "dont-care", "free": [],
                "args": [{"id": left, "reps": [case.rep]}, {"id": right, "reps": [case.rep]}],
                "type_reps": ["int"], "body": {"e": "case",
                    "scrut": {"e": "op", "op": {"k": "primop", "name": case.primitive},
                              "args": [{"var": left}, {"var": right}], "result_reps": ["int"]},
                    "binder": {"id": case_id, "reps": ["int"]}, "alt_type": {"t": "prim", "rep": "int"},
                    "alts": [{"con": {"c": "default"}, "binders": [],
                              "rhs": {"e": "lit", "lit": {"l": "number", "type": "int", "value": "29"}}},
                             {"con": {"c": "lit", "lit": {"l": "number", "type": "int", "value": "1"}},
                              "binders": [], "rhs": {"e": "lit", "lit": {"l": "number", "type": "int", "value": "17"}}}]}}}] }]}


class FpCompareCasePureChecks(unittest.TestCase):
    """Source, result-format and exact-case controls; no compiler/JVM launch."""
    def test_original_sources_and_edge_facts(self):
        expected = {
            "lt": (17,29,29,29,29,29,17,29,17,29),
            "le": (17,29,17,17,29,29,17,29,17,17),
            "gt": (29,17,29,29,29,29,29,17,29,29),
            "ge": (29,17,17,17,29,29,29,17,29,17),
            "eq": (29,29,17,17,29,29,29,29,29,17),
            "ne": (17,17,29,29,17,17,17,17,17,29),
        }
        for case in CASES:
            with self.subTest(case=case.label):
                _fixture_source(self, case)
                self.assertEqual(_expected_values(case), expected[case.predicate][:len(case.pairs)])
                rows = b"".join(str(x).encode() + b"\n" for x in _expected_values(case))
                self.assertEqual(_check_output(self, case, rows), _expected_values(case))

    def test_exact_case_shape_and_refusal_mutants(self):
        for case in CASES:
            baseline = _synthetic_document(case)
            self.assertEqual(_worker_candidate(baseline, case)["name"], case.worker)
            mutations = (
                lambda d: d["bindings"][0]["binds"][0]["rhs"]["body"]["scrut"]["op"].update(name="unsupportedFloatCompare#"),
                lambda d: d["bindings"][0]["binds"][0]["rhs"]["body"]["scrut"]["args"].reverse(),
                lambda d: d["bindings"][0]["binds"][0]["rhs"]["body"]["alts"].pop(),
                lambda d: d["bindings"][0]["binds"][0]["rhs"].update(free=[{"var": d["bindings"][0]["binds"][0]["rhs"]["args"][0]["id"]}]),
                lambda d: d["bindings"][0]["binds"][0]["rhs"]["type_reps"].__setitem__(0, "float"),
            )
            for change in mutations:
                mutant = copy.deepcopy(baseline)
                change(mutant)
                with self.assertRaises((AssertionError, ValueError)):
                    _worker_candidate(mutant, case)

    def test_plan_gate_and_physical_opcode_mutants_refuse(self):
        source, doc_bytes = b"synthetic only", b"synthetic document only"
        for case in CASES:
            worker = {"unit": "main", "module": "Main", "name": case.worker, "ns": "v"}
            plan = _synthetic_plan(case, worker, source, doc_bytes)
            _check_plan(self, plan, case, source, doc_bytes, worker)
            for change in (lambda p: p["admission"].update(gate="native-plan-v1.5"),
                           lambda p: p["code"].__setitem__(-len(p["code"])+11, {"op": "nop"})):
                mutant = copy.deepcopy(plan)
                change(mutant)
                with self.assertRaises(AssertionError):
                    _check_plan(self, mutant, case, source, doc_bytes, worker)

    def test_observation_parser_rejects_shape_and_values(self):
        for case in CASES:
            good = b"".join(str(x).encode() + b"\n" for x in _expected_values(case))
            for bad in (good[:-1], good + b"\n", good.replace(b"17", b"017", 1),
                        good.replace(b"17", b"18", 1), good.replace(b"\n", b"\r\n", 1)):
                with self.subTest(case=case.label, output=bad[:24]), self.assertRaises((AssertionError, ValueError)):
                    _check_output(self, case, bad)


if __name__ == "__main__":
    unittest.main()
