#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""One original captured Word# local join, 24 observations, two copied JARs.

Fresh pinned -O1 capture must retain the exact original jumped-to closure,
capture and strict tail arguments. Source syntax, that shape, unique automatic
selection and native/JVM qualification remain BET/UNRUN until an admitted run
uses a newly integrated, built and installed compiler supporting this family.
The existing installed IntJoin compiler does not qualify WordJoin.

Reuse the unchanged WordPrimitiveCase runtime code object, with only family
callbacks in a private globals dictionary, and the unchanged IntJoin receipt,
candidate and physical-model functions. Actual compiler, native oracle, JAR,
validation, sandbox and cleanup calls are never mocked or substituted. Bind this
file AND all reused driver sources, and recheck them after both launches.
The reused runtime preserves CPU60/compile300/run120, exactly-once compiler
sandboxing, recorded entry/runMainIO, owned processes and extracted-asset cleanup.
Its work-directory/progress labels retain the reused driver name; its unsigned
observations and recorded WordJoin fixture/attribution identify the actual case.
External complete-tree admission is required; a lease marker is no proof.
An absent prerequisite loudly skips and is NOT a qualified acceptance.
"""
from __future__ import annotations

import ast
import copy
import importlib.util
import os
import re
import sys
import types
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]


def _load(name, path):
    spec = importlib.util.spec_from_file_location(name, ROOT / path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


joins = _load("int_join_for_word_join", "tests/e2e/test_native_int_join_pipeline.py")
runtime = _load("word_runtime_for_word_join", "tests/e2e/test_native_word_primitive_case_pipeline.py")
common, canonical, shared = runtime.common, runtime.canonical, runtime.shared
_same, _sha = common._same, common._sha
_keys, _binder, _var = joins._keys, joins._binder, joins._var
PLAN_PATH, RECEIPT_PATH, DOC_PATH = common.PLAN_PATH, common.RECEIPT_PATH, common.DOC_PATH
FIXTURE = "native-hs/plan/fixtures/plan-word-join/join/Main.hs"
FIXTURE_SHA256 = "8b5767ce65fbb71d1c6310438f1147e5741a0d3296b7b8074dcc5ab10c26e393"
MAX_WORD = (1 << 64) - 1
INPUTS = ((0, 0), (0, 1), (0, 18446744073709551615), (1, 7), (7, 1),
          (18446744073709551615, 7), (7, 18446744073709551615),
          (18446744073709551609, 1), (1, 18446744073709551609),
          (18446744073709551609, 18446744073709551615),
          (18446744073709551615, 18446744073709551609), (42, 17),
          (18446744073709551574, 17), (17, 18446744073709551574),
          (9223372036854775807, 0), (9223372036854775808, 0),
          (9223372036854775807, 1), (9223372036854775808, 18446744073709551615),
          (9223372036854775807, 9223372036854775807),
          (9223372036854775808, 9223372036854775808),
          (9223372036854775808, 9223372036854775807),
          (9223372036854775807, 9223372036854775808),
          (18446744073709551615, 1), (18446744073709551615, 18446744073709551615))


class WordJoinCase:
    label, rep, fixture, source_sha256 = "WordJoin", "word", FIXTURE, FIXTURE_SHA256
    probes = INPUTS


CASE = WordJoinCase()
SLOTS = copy.deepcopy(joins.SLOTS)


def _reference(x, y):
    # Original unsigned Haskell source law, independent of plan/stack/labels.
    argument = (x - 1) % (1 << 64) if x == 0 else (x + 1) % (1 << 64)
    return (argument + y) % (1 << 64)


def _check_exact(test, case, data):
    rows = data.split(b"\n")
    if len(rows) != 25 or rows[-1] != b"":
        raise ValueError("24 full unsigned observations and one final LF required")
    for row in rows[:-1]:
        if (len(row) > 20 or re.fullmatch(rb"(?:0|[1-9][0-9]*)", row) is None
                or int(row) > MAX_WORD):
            raise ValueError("noncanonical or out-of-range unsigned observation")
    test.assertEqual([int(row) for row in rows[:-1]], [_reference(*pair) for pair in case.probes])
    return rows[:-1]


def _fixture_source(test, case):
    source = (ROOT / case.fixture).read_bytes()
    test.assertEqual(_sha(source), case.source_sha256, "frozen original WordJoin source changed")
    return source


def _expected_code(_case=None):
    # The frozen Word template differs at the zero branch, not by an unsigned
    # ordering bias. All other physical transport/join instructions are shared.
    code = joins._expected_code()
    code[14] = {"op": "ifeq", "target": "zero"}
    code[20]["name"] = "zero"
    return code


def _literal(number, rep="word"):
    return {"l": "number", "type": rep, "value": str(number)}


def _op(name, args, rep="word"):
    return {"e": "op", "op": {"k": "primop", "name": name}, "args": args, "result_reps": [rep]}


def _require_op(value, name, args, rep="word"):
    if not _same(value, _op(name, args, rep)):
        raise ValueError("exact canonical primitive, operand identity/literal or result rep differs")


def _closure(value, update, arity, free):
    _keys(value, "kind update ccs free args body type_reps")
    if (value["kind"] != "closure" or value["update"] != update
            or value["ccs"] not in ("current", "dont-care")
            or not _same(value["free"], free) or value["type_reps"] != ["word"]
            or not isinstance(value["args"], list) or len(value["args"]) != arity):
        raise ValueError("closed/nonprofiling exact Word closure differs")
    return [_binder(arg, "word") for arg in value["args"]]


def _case(value, count, rep):
    _keys(value, "e scrut binder alt_type alts")
    if (value["e"] != "case" or not _same(value["alt_type"], {"t": "prim", "rep": rep})
            or not isinstance(value["alts"], list) or len(value["alts"]) != count):
        raise ValueError("strict primitive case count/representation differs")
    identity = _binder(value["binder"], rep)
    for alt in value["alts"]:
        _keys(alt, "con binders rhs")
        if alt["binders"] != []:
            raise ValueError("primitive alternatives cannot bind arguments")
    if not _same(value["alts"][0]["con"], {"c": "default"}):
        raise ValueError("DEFAULT must be first")
    return identity


def _join_shape(rhs):
    x, y = _closure(rhs, "reentrant", 2, [])
    body = rhs["body"]
    _keys(body, "e rec binds body")
    if (body["e"] != "let-no-escape" or body["rec"] is not False
            or not isinstance(body["binds"], list) or len(body["binds"]) != 1):
        raise ValueError("one original nonrecursive let-no-escape required")
    binding = body["binds"][0]
    _keys(binding, "binder rhs")
    finish = _binder(binding["binder"], "lifted")
    z, = _closure(binding["rhs"], "jumped-to", 1, [y])
    _require_op(binding["rhs"]["body"], "plusWord#", [_var(z), _var(y)])
    branch = body["body"]
    comparison = _case(branch, 2, "int")
    _require_op(branch["scrut"], "eqWord#", [_var(x), {"lit": _literal(0)}], "int")
    if not _same(branch["alts"][1]["con"], {"c": "lit", "lit": _literal(1, "int")}):
        raise ValueError("zero branch needs canonical int literal1, not Word1")
    locals_ = [x, y, finish, z, comparison]
    for alt, operator in zip(branch["alts"], ("plusWord#", "minusWord#")):
        strict = alt["rhs"]
        argument = _case(strict, 1, "word")
        _require_op(strict["scrut"], operator, [_var(x), {"lit": _literal(1)}])
        if not _same(strict["alts"][0]["rhs"], {"e": "app", "fun": finish, "args": [_var(argument)]}):
            raise ValueError("tail application must use SAME full join and argument IDs")
        locals_.append(argument)
    if len({canonical.render(identity) for identity in locals_}) != len(locals_):
        raise ValueError("all local full identities must be distinct")
    return {"formals": [x, y], "join": finish, "capture": y, "join_formal": z,
            "comparison_binder": comparison, "argument_binders": locals_[-2:]}


def _candidates(document):
    scope = dict(joins._candidates.__globals__, _join_shape=_join_shape, CASE=CASE)
    return types.FunctionType(joins._candidates.__code__, scope)(document)


def _check_receipt(test, case, jar, source):
    # Preserve full-ID/ordinal/recorded-method/class/DOC/entry/runMainIO checks.
    scope = dict(joins._check_receipt.__globals__, _expected_code=_expected_code,
                 _candidates=_candidates, _join_shape=_join_shape, SLOTS=SLOTS)
    return types.FunctionType(joins._check_receipt.__code__, scope)(test, case, jar, source)


REUSED_FILES = {"word_runtime_driver": Path(runtime.__file__),
                "int_join_evidence": Path(joins.__file__),
                "int_model_dependency": Path(joins.runtime.__file__)}


def _family_binding(path):
    result = common._file_binding(path)
    if Path(path).resolve() == Path(__file__).resolve():
        result["reused_sources"] = {name: common._file_binding(source) for name, source in REUSED_FILES.items()}
    return result


def _assert_family_bindings(test, bindings):
    ordinary = copy.deepcopy(bindings)
    reused = ordinary["test"].pop("reused_sources")
    test.assertEqual(set(reused), set(REUSED_FILES))
    common._assert_file_bindings(test, ordinary)
    common._assert_file_bindings(test, reused)


def _bound_driver():
    scope = dict(runtime._run_case.__globals__)
    scope.update(__file__=__file__, _fixture_source=_fixture_source, _check_exact=_check_exact,
                 _check_receipt=_check_receipt, _file_binding=_family_binding,
                 _assert_file_bindings=_assert_family_bindings)
    return types.FunctionType(runtime._run_case.__code__, scope, "run_original_word_join")


class NativeWordJoinPipeline(unittest.TestCase):
    def test_join(self):
        _bound_driver()(self, CASE)


def _sample_document():
    """Synthetic partial parser evidence only, never a captured/validated DOC."""
    document = joins._sample_document()
    raw = document["bindings"][0]["binds"][0]
    raw["binder"]["id"]["name"] = "rawJoinWord"
    rhs = raw["rhs"]
    x, y = [copy.deepcopy(arg["id"]) for arg in rhs["args"]]
    rhs["type_reps"] = ["word"]
    for arg in rhs["args"]:
        arg["reps"] = ["word"]
    join = rhs["body"]["binds"][0]["rhs"]
    join["type_reps"], join["args"][0]["reps"] = ["word"], ["word"]
    join["body"] = _op("plusWord#", [_var(join["args"][0]["id"]), _var(y)])
    branch = rhs["body"]["body"]
    branch["scrut"] = _op("eqWord#", [_var(x), {"lit": _literal(0)}], "int")
    for alt, operator in zip(branch["alts"], ("plusWord#", "minusWord#")):
        strict = alt["rhs"]
        strict["binder"]["reps"] = ["word"]
        strict["alt_type"]["rep"] = "word"
        strict["scrut"] = _op(operator, [_var(x), {"lit": _literal(1)}])
    document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [_var(raw["binder"]["id"])]
    return document


def _physical_result(code, x, y):
    # LONG execution is signed internally; only the external Word bit-pattern
    # interpretation changes. No unsigned comparison or stdout normalization.
    result, peak = joins._physical_result(code, joins._wrap(x), joins._wrap(y))
    return result % (1 << 64), peak


class WordJoinEvidenceChecks(unittest.TestCase):
    """Fake archives/classes exercise refusals; they never prove execution."""
    source = b"synthetic WordJoin parser evidence, not an execution oracle\n"
    maxDiff = None

    def archive(self, *, document=None, plan_change=None, link_change=None, **kwargs):
        def plan(value):
            value.update(code=_expected_code(), slots=copy.deepcopy(SLOTS))
            if plan_change:
                plan_change(value)
        def link(value):
            value["bindings"][0].update(arity=2, arg_reps=["word", "word"])
            if link_change:
                link_change(value)
        return runtime.WordPrimitiveCaseEvidenceChecks.archive(self, CASE,
            document=_sample_document() if document is None else document,
            plan_change=plan, link_change=link, **kwargs)

    def refuse_source(self, change):
        document = _sample_document()
        change(document["bindings"][0]["binds"][0]["rhs"])
        with self.assertRaises((AssertionError, ValueError)):
            _check_receipt(self, CASE, self.archive(document=document), self.source)

    def test_exact_evidence_recorded_method_and_nonprofiling(self):
        result = _check_receipt(self, CASE, self.archive(), self.source)
        self.assertEqual(result["method"], {"owner": "hs/main/Main", "name": "b23"})
        self.assertTrue(result["entry_reachable_runMainIO"])
        self.assertEqual(result["linked_binding"]["arg_reps"], ["word", "word"])
        self.assertEqual(result["captured_join"]["capture"], result["captured_join"]["formals"][1])
        self.assertEqual(len(_expected_code()), 38)
        self.assertEqual([(i, op["name"], op["initialized"]) for i, op in enumerate(_expected_code())
                          if op["op"] == "label"],
                         [(0, "entry", [0, 1]), (20, "zero", [0, 1, 2, 4]), (26, "join", [0, 1, 2, 4, 6])])
        document = _sample_document()
        rhs = document["bindings"][0]["binds"][0]["rhs"]
        rhs["ccs"] = rhs["body"]["binds"][0]["rhs"]["ccs"] = "dont-care"
        _check_receipt(self, CASE, self.archive(document=document), self.source)

    def test_word_arithmetic_int_comparison_rep_contrast(self):
        rhs = _sample_document()["bindings"][0]["binds"][0]["rhs"]
        branch = rhs["body"]["body"]
        self.assertEqual(branch["binder"]["reps"], ["int"])
        self.assertEqual(branch["scrut"]["result_reps"], ["int"])
        self.assertEqual(branch["scrut"]["args"][1]["lit"]["type"], "word")
        self.assertEqual(branch["alts"][1]["con"]["lit"]["type"], "int")
        for change in (
            lambda r: r.update(type_reps=["int"]), lambda r: r["args"][0].update(reps=["int"]),
            lambda r: r["body"]["body"]["binder"].update(reps=["word"]),
            lambda r: r["body"]["body"]["alt_type"].update(rep="word"),
            lambda r: r["body"]["body"]["scrut"].update(result_reps=["word"]),
            lambda r: r["body"]["body"]["alts"][1]["con"]["lit"].update(type="word"),
            lambda r: r["body"]["body"]["alts"][0]["rhs"]["binder"].update(reps=["int"]),
            lambda r: r["body"]["binds"][0]["rhs"].update(type_reps=["int"]),
        ):
            with self.subTest(change=change):
                self.refuse_source(change)
        self.assertEqual(_candidates(joins._sample_document()), [])

    def test_closed_nonrecursive_local_join_and_context_refusals(self):
        for change in (
            lambda r: r.update(update="jumped-to"), lambda r: r.update(free=[r["args"][1]["id"]]),
            lambda r: r.update(ccs="caf"), lambda r: r.update(dead_end=True),
            lambda r: r["body"].update(e="let"), lambda r: r["body"].update(rec=True),
            lambda r: r["body"]["binds"].append(copy.deepcopy(r["body"]["binds"][0])),
            lambda r: r["body"]["binds"][0]["rhs"].update(update="reentrant"),
            lambda r: r["body"]["binds"][0]["rhs"].update(ccs="singleton"),
            lambda r: r["body"]["binds"][0]["rhs"].update(dead_end=True),
            lambda r: r["body"]["binds"][0]["binder"].update(exported=False),
            lambda r: r.update(body={"e": "tick", "tick": "source", "body": r["body"]}),
        ):
            with self.subTest(change=change):
                self.refuse_source(change)

    def test_exact_capture_full_ids_local_freshness_and_body_refusals(self):
        for change in (
            lambda r: r["body"]["binds"][0]["rhs"].update(free=[]),
            lambda r: r["body"]["binds"][0]["rhs"].update(free=[r["args"][0]["id"]]),
            lambda r: r["body"]["binds"][0]["rhs"]["body"]["args"][1]["var"].update(ord=9),
            lambda r: r["body"]["binds"][0]["rhs"]["body"]["op"].update(name="minusWord#"),
            lambda r: r["body"]["binds"][0]["rhs"]["body"].update(result_tycon={}),
            lambda r: r["body"]["binds"][0]["rhs"]["args"][0]["id"].update(parent=""),
            lambda r: r["body"]["body"]["binder"].update(id=r["args"][0]["id"]),
            lambda r: r["body"]["body"]["alts"][1]["rhs"]["binder"].update(
                id=r["body"]["body"]["alts"][0]["rhs"]["binder"]["id"]),
        ):
            with self.subTest(change=change):
                self.refuse_source(change)

    def test_comparison_literal_and_strict_tail_argument_refusals(self):
        for change in (
            lambda r: r["body"]["body"]["alts"].reverse(),
            lambda r: r["body"]["body"]["scrut"]["op"].update(name="ltWord#"),
            lambda r: r["body"]["body"]["scrut"]["args"][1]["lit"].update(value="-0"),
            lambda r: r["body"]["body"]["scrut"]["args"][1]["lit"].update(type="int"),
            lambda r: r["body"]["body"]["scrut"]["args"][0]["var"].update(ord=999),
            lambda r: r["body"]["body"]["alts"][0]["rhs"]["scrut"]["op"].update(name="minusWord#"),
            lambda r: r["body"]["body"]["alts"][1]["rhs"]["scrut"]["args"].reverse(),
            lambda r: r["body"]["body"]["alts"][0]["rhs"]["alts"][0]["rhs"]["fun"].update(ord=8),
            lambda r: r["body"]["body"]["alts"][0]["rhs"]["alts"][0]["rhs"]["args"].clear(),
        ):
            with self.subTest(change=change):
                self.refuse_source(change)

    def test_optional_ord_full_top_identity_collisions_and_reachability(self):
        for ordinal in (None, 0, 2147483647):
            document = _sample_document()
            ident = document["bindings"][0]["binds"][0]["binder"]["id"]
            ident.pop("ord", None)
            if ordinal is not None:
                ident["ord"] = ordinal
            document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [_var(ident)]
            self.assertEqual(_check_receipt(self, CASE, self.archive(document=document), self.source)["identity"], ident)
            with self.assertRaises(AssertionError):
                _check_receipt(self, CASE, self.archive(document=document,
                    link_change=lambda l: l["bindings"][0]["id"].update(ord=9)), self.source)
        for change in (
            lambda d: d["bindings"][0].update(rec=True),
            lambda d: d["bindings"].append(copy.deepcopy(d["bindings"][0])),
            lambda d: d["bindings"].append({"kind": "string", "bytes": "00",
                "binder": copy.deepcopy(d["bindings"][0]["binds"][0]["binder"])}),
            lambda d: d["bindings"][2]["binds"][0]["rhs"]["body"].update(args=[]),
        ):
            document = _sample_document()
            change(document)
            with self.subTest(change=change), self.assertRaises((ValueError, AssertionError)):
                _check_receipt(self, CASE, self.archive(document=document), self.source)
        document = _sample_document()
        collision = copy.deepcopy(document["bindings"][0])
        collision["binds"][0]["binder"]["id"]["ord"] = 999
        collision["binds"][0]["rhs"]["body"] = {"e": "lit", "lit": _literal(0)}
        document["bindings"].append(collision)
        self.assertEqual(len(_candidates(document)), 1)
        with self.assertRaises(AssertionError):
            _check_receipt(self, CASE, self.archive(document=document), self.source)

    def test_rehashed_wire_gate_bank_slots_and_targets_refuse(self):
        changes = [lambda p: p["admission"].update(gate="native-plan-v1.1"),
                   lambda p: p["slots"].pop(), lambda p: p["method"].update(name="b023"),
                   lambda p: p["method"].update(owner="hs/other/Main"),
                   lambda p: p["limits"].update(max_instructions=65)]
        for index, field, value in ((8, "value", 0), (14, "op", "iflt"), (18, "slot", 4),
                                   (25, "target", "zero"), (27, "slot", 2), (28, "slot", 2),
                                   (30, "slot", 6), (36, "value", 0)):
            changes.append(lambda p, i=index, k=field, v=value: p["code"][i].update({k: v}))
        changes.append(lambda p: p["code"][26].update(initialized=[0, 1, 2, 4]))
        for change in changes:
            with self.subTest(change=change), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, CASE, self.archive(plan_change=change), self.source)
        swapped = _expected_code()
        swapped[27], swapped[28] = swapped[28], swapped[27]
        self.assertEqual(_physical_result(swapped, 2, 7)[0], _reference(2, 7))
        with self.assertRaises(AssertionError):
            _check_receipt(self, CASE, self.archive(plan_change=lambda p: p.update(code=swapped)), self.source)
        # Addition operands commute; the latter is ONLY an exact-wire witness.

    def test_receipt_link_class_entry_launcher_and_canonical_refusals(self):
        for keyword, change in (
            ("receipt_change", lambda r: r.update(class_sha256="0" * 64)),
            ("receipt_change", lambda r: r.update(source_sha256="0" * 64)),
            ("link_change", lambda l: l["bindings"][0].update(arity=1)),
            ("link_change", lambda l: l["bindings"][0].update(arg_reps=["word", "int"])),
            ("link_change", lambda l: l["bindings"][0].update(result_reps=["int"])),
            ("link_change", lambda l: l["bindings"][0].update(label=24)),
            ("link_change", lambda l: l["bindings"].append(copy.deepcopy(l["bindings"][0]))),
            ("entry_change", lambda e: e.update(io=False)),
        ):
            with self.subTest(keyword=keyword), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, CASE, self.archive(**{keyword: change}), self.source)
        for missing in ((PLAN_PATH,), (DOC_PATH,), ("ghcjvm/rts/JarMain.class",)):
            with self.assertRaises(AssertionError):
                _check_receipt(self, CASE, self.archive(missing=missing), self.source)
        with self.assertRaises(AssertionError):
            _check_receipt(self, CASE, self.archive(manifest=b"Main-Class: wrong.Main\r\n\r\n"), self.source)
        for raw in (b" {}", canonical.render(_sample_document()) + b"\n"):
            with self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, CASE, self.archive(raw_document=raw), self.source)


class WordJoinModelChecks(unittest.TestCase):
    def test_independent_unsigned_source_law_and_physical_bounds(self):
        edges = (0, 1, 2, 7, 42, (1 << 32) - 1, 1 << 32, (1 << 63) - 1, 1 << 63, MAX_WORD)
        for x, y in INPUTS + tuple((x, y) for x in edges for y in edges):
            actual, peak = _physical_result(_expected_code(), x, y)
            self.assertEqual(actual, _reference(x, y))
            self.assertEqual(peak, 4)
        self.assertEqual(_reference(0, 0), MAX_WORD)
        self.assertEqual(_reference(MAX_WORD, 1), 1)
        self.assertEqual(_reference(1 << 63, 0), (1 << 63) + 1)
        self.assertEqual(max(s["start"] + s["cat"] for s in SLOTS), 10)

    def test_meaningful_equality_capture_argument_store_and_join_mutants(self):
        for index, key, value, pair in ((14, "op", "iflt", (0, 7)),
                                       (14, "op", "iflt", (1 << 63, 7)),
                                       (17, "op", "lsub", (2, 7)),
                                       (23, "op", "ladd", (0, 7)),
                                       (28, "slot", 2, (2, 7))):
            code = _expected_code()
            code[index][key] = value
            self.assertNotEqual(_physical_result(code, *pair)[0], _reference(*pair))
        for index, key, value in ((18, "slot", 4), (25, "target", "zero"),
                                  (26, "initialized", [0, 1, 2, 4]), (30, "slot", 6), (36, "value", 0)):
            code = _expected_code()
            code[index][key] = value
            with self.subTest(index=index), self.assertRaises((ValueError, KeyError)):
                _physical_result(code, 1 if index == 18 else 0, 7)

    def test_exact_unsigned_stdout_never_masked_or_normalized(self):
        good = b"".join(f"{_reference(*pair)}\n".encode() for pair in INPUTS)
        _check_exact(self, CASE, good)
        for head in (b"-1", b"+1", b"01", b"18446744073709551616", b"0", b"1.0"):
            with self.assertRaises((ValueError, AssertionError)):
                _check_exact(self, CASE, head + b"\n" + good.split(b"\n", 1)[1])
        for bad in (good[:-1], good + b"\n", good.replace(b"\n", b"\r\n")):
            with self.assertRaises(ValueError):
                _check_exact(self, CASE, bad)


class WordJoinReuseChecks(unittest.TestCase):
    def test_frozen_fixture_and_original_24_pair_pool(self):
        source = _fixture_source(self, CASE).decode("utf-8")
        probes = source.split("probes =\n", 1)[1].split("\n\nmain", 1)[0].strip()
        self.assertEqual(tuple(ast.literal_eval(probes)), INPUTS)
        self.assertEqual(len(INPUTS), 24)
        self.assertIn("{-# NOINLINE rawJoinWord #-}", source)
        self.assertIn("{-# NOINLINE finish #-}", source)
        self.assertIn("finish z = plusWord# z y", source)
        self.assertIn("1# -> finish (minusWord# x 1##)", source)
        self.assertIn("_ -> finish (plusWord# x 1##)", source)

    def test_original_child_calls_callbacks_and_all_reused_source_bindings(self):
        driver = _bound_driver()
        self.assertIs(driver.__code__, runtime._run_case.__code__)
        for name in ("_run_compiler", "_run_native_oracle", "demo", "jvm_sandbox", "plan_mvp"):
            self.assertIs(driver.__globals__[name], runtime._run_case.__globals__[name])
        self.assertIs(driver.__globals__["_check_receipt"], _check_receipt)
        self.assertIs(driver.__globals__["_check_exact"], _check_exact)
        self.assertEqual(runtime.COMPILE_TIMEOUT, 300)
        self.assertEqual(common.demo.RUN_TIMEOUT, 120)
        binding = _family_binding(Path(__file__))
        self.assertEqual(binding["reused_sources"], {k: common._file_binding(p) for k, p in REUSED_FILES.items()})
        _assert_family_bindings(self, {"test": binding})
        for name in REUSED_FILES:
            changed = copy.deepcopy(binding)
            changed["reused_sources"][name]["sha256"] = "0" * 64
            with self.subTest(name=name), self.assertRaises(AssertionError):
                _assert_family_bindings(self, {"test": changed})

    def test_absent_admission_is_skip_before_children_not_acceptance(self):
        with mock.patch.dict(os.environ, {}, clear=True), mock.patch.object(
                runtime.plan_mvp, "need_leased", side_effect=unittest.SkipTest("no admission")), \
                mock.patch(__name__ + "._fixture_source", return_value=b"pure boundary only"), \
                mock.patch.object(common.demo, "run_child", side_effect=AssertionError("child forbidden")) as child:
            with self.assertRaises(unittest.SkipTest):
                _bound_driver()(self, CASE)
            child.assert_not_called()

    def test_actual_reused_cleanup_assertions_reject_fake_residue(self):
        parsed = ast.parse(Path(runtime.__file__).read_text())
        function = next(n for n in parsed.body if isinstance(n, ast.FunctionDef) and n.name == "_run_case")
        checks = [copy.deepcopy(n) for n in ast.walk(function)
                  if isinstance(n, ast.Expr) and isinstance(n.value, ast.Call)
                  and isinstance(n.value.func, ast.Attribute)
                  and n.value.func.attr in ("assertEqual", "assertTrue")
                  and n.value.args and isinstance(n.value.args[0], ast.Name)
                  and n.value.args[0].id in {"delta", "probe_ok", "pids", "assets"}]
        self.assertEqual(len(checks), 4)
        code = compile(ast.fix_missing_locations(ast.Module(body=checks, type_ignores=[])),
                       "<actual Word driver cleanup assertions>", "exec")
        clean = {"test": self, "delta": {"tmp": [], "home": []}, "probe_ok": True, "pids": [], "assets": []}
        exec(code, clean.copy())
        for key, value in (("delta", {"tmp": ["native-assets/leak"], "home": []}),
                           ("delta", {"tmp": [], "home": ["guest-leak"]}),
                           ("probe_ok", False), ("pids", [12345]), ("assets", ["native-assets/leak"])):
            with self.subTest(key=key), self.assertRaises(AssertionError):
                exec(code, {**clean, key: value})


if __name__ == "__main__":
    unittest.main()
