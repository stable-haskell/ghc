#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""One original captured Int# local join through the installed automatic CLI.

The denominator is one committed source, 24 fresh native observations and two
copied-only JAR launches. Fresh pinned -O1 capture MUST retain the exact local
jumped-to closure, capture, strict arguments and full identities below. Neither
NOINLINE nor these synthetic controls prove that capture or unique eligibility.
Haskell syntax, capture, native and JVM qualification remain BET/UNRUN until an
admitted controller runs a newly integrated, built and installed compiler.

Reuse the maintained primitive-case runtime driver with only family callbacks
bound in a private globals dictionary: no compile/capture/selection/native/JAR
call is mocked or replaced in the actual path. Both driver and this callback
file are byte-bound in inputs.json and checked again after both launches. The
same exactly-once compiler sandbox, CPU60, compile300/run120, native oracle,
entry/runMainIO, copied JAR and process/asset cleanup boundaries apply. External
complete-tree admission remains required; a lease marker alone is not proof.
Absent admission loudly skips and is NOT acceptance. Explicit compiler timings,
if requested, retain the existing driver's diagnostic-only interpretation.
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
import zipfile
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("runtime_for_int_join",
    ROOT / "tests/e2e/test_native_int_primitive_case_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
runtime = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = runtime
SPEC.loader.exec_module(runtime)
common, tree_helpers, canonical, shared = runtime.common, runtime.tree_helpers, runtime.canonical, runtime.shared
_same, _sha, _json = common._same, common._sha, common._json
_identity, _local, _ordinal = common._identity, common._local, common._ordinal
_top_entries = common._top_entries
_require_reachable = common._require_reachable
PLAN_PATH, RECEIPT_PATH, DOC_PATH = common.PLAN_PATH, common.RECEIPT_PATH, common.DOC_PATH
FIXTURE = "native-hs/plan/fixtures/plan-int-join/join/Main.hs"
FIXTURE_SHA256 = "94a39993e36225841b91e56309e76bf6d42631a7f8642f0252efd25a8101220c"
INPUTS = ((0, 0), (0, 1), (0, -1), (1, 7), (7, 1), (-1, 7), (7, -1),
          (-7, 1), (1, -7), (-7, -1), (-1, -7), (42, 17), (-42, 17), (17, -42),
          (9223372036854775807, 0), (-9223372036854775808, 0),
          (9223372036854775807, 1), (-9223372036854775808, -1),
          (9223372036854775807, 9223372036854775807),
          (-9223372036854775808, -9223372036854775808),
          (-9223372036854775808, 9223372036854775807),
          (9223372036854775807, -9223372036854775808),
          (2147483648, -2147483649), (-2147483649, 2147483648))


class JoinCase:
    label, rep, fixture, source_sha256 = "Join", "int", FIXTURE, FIXTURE_SHA256
    probes = INPUTS


CASE = JoinCase()
SLOTS = [{"start": n, "cat": 2, "type": "long"} for n in (2, 4, 6, 8)]


def _wrap(value):
    return ((value + (1 << 63)) % (1 << 64)) - (1 << 63)


def _reference(x, y):
    # Source arithmetic, independent of plan instructions/labels/stack model.
    argument = _wrap(x - 1) if x < 0 else _wrap(x + 1)
    return _wrap(argument + y)


def _check_exact(test, case, data):
    rows = data.split(b"\n")
    if len(rows) != 25 or rows[-1] != b"":
        raise ValueError("24 full signed rows and exactly one final LF required")
    for row in rows[:-1]:
        if (len(row) > 20 or re.fullmatch(rb"(?:0|-[1-9][0-9]*|[1-9][0-9]*)", row) is None
                or not -(1 << 63) <= int(row) < (1 << 63)):
            raise ValueError("noncanonical or out-of-range signed observation")
    test.assertEqual([int(row) for row in rows[:-1]], [_reference(*pair) for pair in case.probes])
    return rows[:-1]


def _fixture_source(test, case):
    source = (ROOT / case.fixture).read_bytes()
    test.assertEqual(_sha(source), case.source_sha256, "frozen original join fixture changed")
    return source


def _expected_code(_case=None):
    def op(opcode, **fields):
        return {"op": opcode, **fields}
    return [op("label", name="entry", initialized=[0, 1]),
        op("aload", slot=1), shared._getfield(), op("ldc_int", value=0), op("laload"), op("lstore", slot=2),
        op("aload", slot=1), shared._getfield(), op("ldc_int", value=1), op("laload"), op("lstore", slot=4),
        op("lload", slot=2), op("ldc_long", value="0"), op("lcmp"), op("iflt", target="negative"),
        op("lload", slot=2), op("ldc_long", value="1"), op("ladd"), op("lstore", slot=6), op("goto", target="join"),
        op("label", name="negative", initialized=[0, 1, 2, 4]),
        op("lload", slot=2), op("ldc_long", value="1"), op("lsub"), op("lstore", slot=6), op("goto", target="join"),
        op("label", name="join", initialized=[0, 1, 2, 4, 6]),
        op("lload", slot=6), op("lload", slot=4), op("ladd"), op("lstore", slot=8),
        op("aload", slot=1), shared._getfield(), op("ldc_int", value=0), op("lload", slot=8),
        op("lastore"), op("ldc_int", value=2), op("ireturn")]


def _keys(value, keys):
    if not isinstance(value, dict) or set(value) != set(keys.split()):
        raise ValueError("unexpected typed source fields")


def _binder(value, rep):
    _keys(value, "id reps")
    if value["reps"] != [rep] or not _local(value["id"]):
        raise ValueError("exact ordinal-bearing local binder/rep required")
    return value["id"]


def _literal(number):
    return {"l": "number", "type": "int", "value": str(number)}


def _op(name, args):
    return {"e": "op", "op": {"k": "primop", "name": name}, "args": args, "result_reps": ["int"]}


def _var(identity):
    return {"var": copy.deepcopy(identity)}


def _require_op(value, name, args):
    if not _same(value, _op(name, args)):
        raise ValueError("operator, exact operands, result reps or result_tycon differ")


def _closure(value, update, arity, free):
    _keys(value, "kind update ccs free args body type_reps")
    if (value["kind"] != "closure" or value["update"] != update
            or value["ccs"] not in ("current", "dont-care")
            or not _same(value["free"], free) or value["type_reps"] != ["int"]
            or not isinstance(value["args"], list) or len(value["args"]) != arity):
        raise ValueError("closed/nonprofiling exact closure envelope differs")
    return [_binder(arg, "int") for arg in value["args"]]


def _case(value, count):
    _keys(value, "e scrut binder alt_type alts")
    if (value["e"] != "case" or not _same(value["alt_type"], {"t": "prim", "rep": "int"})
            or not isinstance(value["alts"], list) or len(value["alts"]) != count):
        raise ValueError("strict primitive Int case envelope differs")
    identity = _binder(value["binder"], "int")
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
        raise ValueError("one nonrecursive original let-no-escape required")
    binding = body["binds"][0]
    _keys(binding, "binder rhs")
    finish = _binder(binding["binder"], "lifted")
    join = binding["rhs"]
    z, = _closure(join, "jumped-to", 1, [y])
    _require_op(join["body"], "+#", [_var(z), _var(y)])
    branch = body["body"]
    comparison = _case(branch, 2)
    _require_op(branch["scrut"], "<#", [_var(x), {"lit": _literal(0)}])
    if not _same(branch["alts"][1]["con"], {"c": "lit", "lit": _literal(1)}):
        raise ValueError("negative branch needs canonical int literal 1")
    locals_ = [x, y, finish, z, comparison]
    for alt, operator in zip(branch["alts"], ("+#", "-#")):
        strict = alt["rhs"]
        argument = _case(strict, 1)
        _require_op(strict["scrut"], operator, [_var(x), {"lit": _literal(1)}])
        if not _same(strict["alts"][0]["rhs"], {"e": "app", "fun": finish, "args": [_var(argument)]}):
            raise ValueError("tail application must use SAME full join/argument IDs")
        locals_.append(argument)
    if len({canonical.render(identity) for identity in locals_}) != len(locals_):
        raise ValueError("local binder identities must all be distinct")
    return {"formals": [x, y], "join": finish, "capture": y, "join_formal": z,
            "comparison_binder": comparison, "argument_binders": locals_[-2:]}


def _candidates(document):
    entries, rec_groups, keys, found = _top_entries(document), set(), set(), []
    for group in document["bindings"]:
        if group.get("kind") == "bind":
            if type(group.get("rec")) is not bool or not group["rec"] and len(group["binds"]) != 1:
                raise ValueError("malformed top binding group")
            if group["rec"]:
                rec_groups.update(id(binding) for binding in group["binds"])
    for entry in entries:
        binder, rhs = entry["binder"], entry.get("rhs")
        identity = binder["id"]
        key = canonical.render(identity)
        if key in keys:
            raise ValueError("duplicate complete top identity, including strings")
        keys.add(key)
        if (id(entry) in rec_groups or set(binder) != {"id", "reps", "exported"}
                or not _identity(identity) or binder["reps"] != ["lifted"]
                or type(binder["exported"]) is not bool):
            continue
        try:
            _join_shape(rhs)
        except (ValueError, TypeError):
            continue
        found.append((identity, CASE.label))
    return found


def _family_binding(path):
    binding = common._file_binding(path)
    if Path(path).resolve() == Path(__file__).resolve():
        # The reused driver's own function still binds the selected callbacks
        # through this file; explicitly retain its separate source preimage.
        binding["reused_runtime_driver"] = common._file_binding(Path(runtime.__file__))
    return binding


def _assert_family_bindings(test, bindings):
    ordinary = copy.deepcopy(bindings)
    driver = ordinary["test"].pop("reused_runtime_driver")
    common._assert_file_bindings(test, ordinary)
    common._assert_file_bindings(test, {"reused_runtime_driver": driver})


def _bound_driver():
    # Private per-invocation function namespace, not patched module globals.
    # Runtime process/sandbox/oracle calls are the original function objects.
    scope = dict(runtime._run_case.__globals__)
    scope.update(__file__=__file__, _fixture_source=_fixture_source, _check_exact=_check_exact,
                 _check_receipt=_check_receipt, _file_binding=_family_binding,
                 _assert_file_bindings=_assert_family_bindings)
    return types.FunctionType(runtime._run_case.__code__, scope, "run_original_join")


class NativeIntJoinPipeline(unittest.TestCase):
    def test_join(self):
        _bound_driver()(self, CASE)


def _check_receipt(test, case, jar, source):
    with zipfile.ZipFile(jar) as archive:
        names = archive.namelist()
        for path in (PLAN_PATH, RECEIPT_PATH, DOC_PATH):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}; ordinary fallback is not captured Int join acceptance")
        receipt, plan_bytes = _json(archive.read(RECEIPT_PATH)), archive.read(PLAN_PATH)
        test.assertIsInstance(receipt, dict)
        test.assertEqual(set(receipt), shared.RECEIPT_KEYS)
        test.assertIs(type(receipt.get("plan_receipt_schema")), int)
        test.assertEqual(receipt["plan_receipt_schema"], 1)
        test.assertEqual(receipt["source_sha256"], _sha(source))
        test.assertEqual(receipt["plan_sha256"], _sha(plan_bytes))
        plan = _json(plan_bytes)
        test.assertEqual(canonical.render(plan), plan_bytes, "plan bytes must retain canonical encoding")
        test.assertIsInstance(plan, dict)
        test.assertEqual(set(plan), shared.PLAN_KEYS)
        worker = plan.get("worker")
        test.assertIsInstance(worker, dict)
        test.assertEqual(set(worker), shared.WORKER_KEYS)
        test.assertTrue(all(isinstance(worker.get(k), str) and worker[k] for k in shared.WORKER_KEYS))
        test.assertEqual(worker.get("ns"), "v")
        test.assertEqual((worker["unit"], worker["module"]), ("main", "Main"),
                         "selected worker must belong to the original document module")
        test.assertTrue(_same(receipt.get("worker"), worker))
        test.assertIs(type(plan.get("plan_schema")), int)
        test.assertEqual(plan["plan_schema"], 1)
        test.assertEqual(plan.get("profile"), "mplan-blockInt-v1")
        test.assertEqual(plan.get("descriptor"), "(Lghcjvm/rts/Fiber;)I")
        for name, expected in (
            ("limits", {"max_slots": 16, "max_instructions": 64, "max_labels": 16}),
            ("reserved", [{"slot": 0, "cat": 1, "type": "ref", "role": "receiver"}, {"slot": 1, "cat": 1, "type": "ref", "role": "fiber"}]),
            ("slots", SLOTS),
            ("regions", []), ("source_meta", {}),
        ):
            test.assertTrue(_same(plan.get(name), expected), f"exact typed v1 {name} differs")
        test.assertTrue(_same(plan.get("code"), _expected_code(case)),
                        "exact 38-op same-method join branches/banks/joins differ")
        document_bytes = archive.read(DOC_PATH)
        document = canonical.parse(document_bytes)
        test.assertEqual(canonical.render(document), document_bytes)
        test.assertIsInstance(document, dict)
        test.assertEqual(document.get("format"), "jstg")
        test.assertEqual(document.get("version"), "2.2-draft")
        test.assertTrue(_same(document.get("module"), {"unit": "main", "name": "Main"}))
        for site in (plan, plan.get("admission")):
            test.assertIsInstance(site, dict)
            test.assertEqual(site.get("doc_sha256"), _sha(document_bytes))
            test.assertEqual(site.get("source_sha256"), _sha(source))
        admission = plan["admission"]
        test.assertEqual(set(admission), shared.ADMISSION_KEYS)
        test.assertEqual(admission.get("gate"), "native-plan-v1")
        test.assertTrue(_same(admission.get("worker"), worker))
        candidates = _candidates(document)
        test.assertEqual(len(candidates), 1, "expected exactly one original captured Int join candidate")
        identity, label = candidates[0]
        test.assertEqual(label, case.label)
        test.assertTrue(all(_same(identity.get(k), worker[k]) for k in shared.WORKER_KEYS))
        matching = [e for e in _top_entries(document)
                    if all(_same(e["binder"]["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(matching), 1, "ambiguous/ghost four-field worker projection")
        method = plan.get("method")
        test.assertIsInstance(method, dict)
        test.assertEqual(set(method), {"owner", "name"})
        owner, name = method.get("owner"), method.get("name")
        test.assertIsInstance(owner, str)
        test.assertTrue(owner.startswith("hs/") and "." not in owner and "\\" not in owner
                        and all(part not in ("", ".", "..") for part in owner.split("/")))
        test.assertEqual(owner, "hs/" + worker["unit"] + "/" + worker["module"].replace(".", "/"),
                         "method owner must match the selected complete worker module")
        test.assertIsInstance(name, str)
        test.assertRegex(name, r"^b(?:0|[1-9][0-9]*)$")
        test.assertLessEqual(len(name), 11)
        test.assertLessEqual(int(name[1:]), 2147483647)
        emitted, link_path = owner + ".class", owner + ".link.json"
        test.assertEqual(receipt.get("emitted_class"), emitted)
        for path in (emitted, link_path):
            test.assertEqual(names.count(path), 1, f"missing/duplicate {path}")
        test.assertEqual(receipt.get("class_sha256"), _sha(archive.read(emitted)))
        test.assertTrue(archive.read(emitted).startswith(b"\xca\xfe\xba\xbe"), "class magic differs")
        link = _json(archive.read(link_path))
        test.assertIsInstance(link, dict)
        test.assertEqual((link.get("format"), link.get("version"), link.get("rts_abi")),
                         ("ghc-jvm-link", 3, "ghc-jvm-rts-0.4-draft"))
        test.assertIs(type(link.get("version")), int)
        test.assertEqual((link.get("unit"), link.get("module"), link.get("class")), ("main", "Main", owner))
        bindings = link.get("bindings")
        test.assertIsInstance(bindings, list)
        linked = [b for b in bindings if isinstance(b, dict) and isinstance(b.get("id"), dict)
                  and all(_same(b["id"].get(k), worker[k]) for k in shared.WORKER_KEYS)]
        test.assertEqual(len(linked), 1, "link must uniquely bind selected worker")
        binding = linked[0]
        test.assertTrue(_same(binding.get("id"), identity), "link lost full ord/identity presence")
        test.assertEqual(binding.get("kind"), "function")
        test.assertNotIn("refusal", binding)
        test.assertIs(type(binding.get("arity")), int)
        test.assertEqual(binding["arity"], 2)
        test.assertTrue(_same(binding.get("arg_reps"), [case.rep, case.rep]))
        test.assertTrue(_same(binding.get("result_reps"), [case.rep]))
        test.assertTrue(_ordinal(binding.get("label")))
        test.assertEqual("b" + str(binding["label"]), name)
        entry = tree_helpers._check_entry(test, archive, names, document)
        _require_reachable(test, document, identity)
        return {"identity": identity, "method": method, "linked_binding": binding,
                "doc_sha256": _sha(document_bytes), "source_sha256": _sha(source),
                "plan_sha256": _sha(plan_bytes), "class_sha256": receipt["class_sha256"],
                "receipt_sha256": _sha(archive.read(RECEIPT_PATH)), "link_sha256": _sha(archive.read(link_path)),
                "case": case.label, "captured_join": _join_shape(matching[0]["rhs"]), **entry}


def _sample_document():
    """Partial synthetic parser evidence, never a captured/validated document."""
    document = tree_helpers._sample_document()
    raw = document["bindings"][0]["binds"][0]
    raw["binder"]["id"]["name"] = "rawJoin"
    rhs = raw["rhs"]
    x, y = [copy.deepcopy(arg["id"]) for arg in rhs["args"]]
    local = lambda name: {"entity": "binding", "ns": "v", "name": name, "ord": 0}
    binder = lambda identity, rep="int": {"id": copy.deepcopy(identity), "reps": [rep]}
    finish, z, condition, plus, minus = map(local, ("finish", "z", "condition", "plus", "minus"))
    def strict(operator, argument):
        return {"e": "case", "scrut": _op(operator, [_var(x), {"lit": _literal(1)}]),
                "binder": binder(argument), "alt_type": {"t": "prim", "rep": "int"},
                "alts": [{"con": {"c": "default"}, "binders": [],
                          "rhs": {"e": "app", "fun": copy.deepcopy(finish), "args": [_var(argument)]}}]}
    rhs.update(ccs="current", update="reentrant", free=[], type_reps=["int"])
    rhs["body"] = {"e": "let-no-escape", "rec": False, "binds": [
        {"binder": binder(finish, "lifted"), "rhs": {
            "kind": "closure", "update": "jumped-to", "ccs": "current", "free": [y],
            "args": [binder(z)], "type_reps": ["int"], "body": _op("+#", [_var(z), _var(y)])}}],
        "body": {"e": "case", "scrut": _op("<#", [_var(x), {"lit": _literal(0)}]),
                 "binder": binder(condition), "alt_type": {"t": "prim", "rep": "int"},
                 "alts": [{"con": {"c": "default"}, "binders": [], "rhs": strict("+#", plus)},
                          {"con": {"c": "lit", "lit": _literal(1)}, "binders": [], "rhs": strict("-#", minus)}]}}
    document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [_var(raw["binder"]["id"])]
    return document


def _physical_result(code, x, y):
    """Independent physical interpreter; models neither a JVM nor validation."""
    labels = {op["name"]: i for i, op in enumerate(code) if op["op"] == "label"}
    if len(labels) != sum(op["op"] == "label" for op in code):
        raise ValueError("duplicate label")
    stack, locals_, bank, initialized = [], {}, [x, y], {0, 1}
    pc, steps, peak = 0, 0, 0
    while pc < len(code):
        steps += 1
        if steps > len(code):
            raise ValueError("unbounded control flow")
        op, jump = code[pc], None
        name = op["op"]
        if name == "label":
            if stack or op["initialized"] != sorted(initialized):
                raise ValueError("nonempty stack or wrong definite initialization")
        elif name == "aload":
            if op["slot"] != 1:
                raise ValueError("not Fiber")
            stack.append(("ref", bank))
        elif name == "getfield":
            if not stack or stack[-1][0] != "ref" or not _same(op, shared._getfield()):
                raise ValueError("not exact word bank")
        elif name == "ldc_int":
            stack.append(("int", op["value"]))
        elif name == "ldc_long":
            stack.append(("long", runtime._int_literal(_literal_text(op["value"]))))
        elif name == "laload":
            index, ref = stack.pop(), stack.pop()
            if index[0] != "int" or ref[0] != "ref" or index[1] not in (0, 1):
                raise ValueError("bad bank read")
            stack.append(("long", ref[1][index[1]]))
        elif name == "lstore":
            value = stack.pop()
            if value[0] != "long" or op["slot"] not in (2, 4, 6, 8):
                raise ValueError("bad LONG store")
            locals_[op["slot"]] = value
            initialized.add(op["slot"])
        elif name == "lload":
            if op["slot"] not in initialized:
                raise ValueError("uninitialized LONG load")
            stack.append(locals_[op["slot"]])
        elif name in ("ladd", "lsub", "lcmp"):
            right, left = stack.pop(), stack.pop()
            if (left[0], right[0]) != ("long", "long"):
                raise ValueError("wrong arithmetic/compare categories")
            value = ((left[1] > right[1]) - (left[1] < right[1]) if name == "lcmp"
                     else _wrap(left[1] + right[1] if name == "ladd" else left[1] - right[1]))
            stack.append(("int" if name == "lcmp" else "long", value))
        elif name in ("ifeq", "iflt"):
            value = stack.pop()
            if value[0] != "int" or stack:
                raise ValueError("bad branch stack")
            if (value[1] == 0 if name == "ifeq" else value[1] < 0):
                jump = op["target"]
        elif name == "goto":
            if stack:
                raise ValueError("bad goto stack")
            jump = op["target"]
        elif name == "lastore":
            value, index, ref = stack.pop(), stack.pop(), stack.pop()
            if (value[0], index[0], ref[0], index[1]) != ("long", "int", "ref", 0):
                raise ValueError("bad result transport")
            ref[1][index[1]] = value[1]
        elif name == "ireturn":
            if stack != [("int", 2)] or bank[1] != y or pc != len(code) - 1:
                raise ValueError("not terminal RETURN2 or changed capture bank")
            return bank[0], peak
        else:
            raise ValueError("unsupported physical instruction")
        peak = max(peak, sum(2 if kind == "long" else 1 for kind, _ in stack))
        if jump is None:
            pc += 1
        else:
            target = labels[jump]
            if target <= pc:
                raise ValueError("non-forward target")
            pc = target
    raise ValueError("missing RETURN")


def _literal_text(text):
    value = _literal(0)
    value["value"] = text
    return value


class JoinEvidenceChecks(unittest.TestCase):
    """Fake class bytes/archives test evidence refusal, not execution validity."""
    source = b"synthetic JOIN evidence only; never an execution oracle\n"
    maxDiff = None

    def archive(self, *, document=None, plan_change=None, link_change=None, **kwargs):
        def plan(value):
            value.update(code=_expected_code(), slots=copy.deepcopy(SLOTS))
            if plan_change:
                plan_change(value)
        def link(value):
            value["bindings"][0].update(arity=2, arg_reps=["int", "int"])
            if link_change:
                link_change(value)
        return runtime.PrimitiveCaseEvidenceChecks.archive(self, CASE,
            document=_sample_document() if document is None else document,
            plan_change=plan, link_change=link, **kwargs)

    def refuse_source(self, change):
        document = _sample_document()
        change(document["bindings"][0]["binds"][0]["rhs"])
        with self.assertRaises((AssertionError, ValueError)):
            _check_receipt(self, CASE, self.archive(document=document), self.source)

    def test_exact_evidence_and_real_recorded_method(self):
        result = _check_receipt(self, CASE, self.archive(), self.source)
        self.assertEqual(result["method"], {"owner": "hs/main/Main", "name": "b23"})
        self.assertTrue(result["entry_reachable_runMainIO"])
        self.assertEqual(result["captured_join"]["capture"], result["captured_join"]["formals"][1])
        self.assertEqual(len(_expected_code()), 38)
        self.assertEqual([(i, op["name"], op["initialized"]) for i, op in enumerate(_expected_code())
                          if op["op"] == "label"],
                         [(0, "entry", [0, 1]), (20, "negative", [0, 1, 2, 4]), (26, "join", [0, 1, 2, 4, 6])])
        document = _sample_document()
        closure = document["bindings"][0]["binds"][0]["rhs"]
        closure["ccs"] = "dont-care"
        closure["body"]["binds"][0]["rhs"]["ccs"] = "dont-care"
        _check_receipt(self, CASE, self.archive(document=document), self.source)

    def test_closure_updates_reps_contexts_and_ticks_refuse(self):
        for change in (
            lambda r: r.update(update="jumped-to"), lambda r: r.update(free=[r["args"][1]["id"]]),
            lambda r: r.update(ccs="caf"), lambda r: r.update(dead_end=True),
            lambda r: r.update(type_reps=["word"]), lambda r: r["args"][0].update(reps=["word"]),
            lambda r: r["body"]["binds"][0]["rhs"].update(update="reentrant"),
            lambda r: r["body"]["binds"][0]["rhs"].update(ccs="singleton"),
            lambda r: r["body"]["binds"][0]["rhs"].update(dead_end=True),
            lambda r: r["body"]["binds"][0]["binder"].update(exported=False),
            lambda r: r["body"]["binds"][0]["binder"].update(reps=["int"]),
            lambda r: r.update(body={"e": "tick", "tick": "source", "body": r["body"]}),
        ):
            with self.subTest(change=change):
                self.refuse_source(change)

    def test_local_nonrec_capture_identity_and_body_refusals(self):
        for change in (
            lambda r: r["body"].update(e="let"), lambda r: r["body"].update(rec=True),
            lambda r: r["body"]["binds"].append(copy.deepcopy(r["body"]["binds"][0])),
            lambda r: r["body"]["binds"][0]["rhs"].update(free=[]),
            lambda r: r["body"]["binds"][0]["rhs"].update(free=[r["args"][0]["id"]]),
            lambda r: r["body"]["binds"][0]["rhs"]["body"]["args"][1]["var"].update(ord=9),
            lambda r: r["body"]["binds"][0]["rhs"]["body"].update(result_tycon={}),
            lambda r: r["body"]["binds"][0]["rhs"]["body"]["op"].update(name="-#"),
            lambda r: r["body"]["binds"][0]["rhs"]["args"][0]["id"].update(parent=""),
            lambda r: r["body"]["body"]["binder"].update(id=r["args"][0]["id"]),
        ):
            with self.subTest(change=change):
                self.refuse_source(change)

    def test_comparison_and_strict_tail_argument_refusals(self):
        for change in (
            lambda r: r["body"]["body"]["alts"].reverse(),
            lambda r: r["body"]["body"]["scrut"]["args"][1]["lit"].update(value="-0"),
            lambda r: r["body"]["body"]["scrut"]["args"][0]["var"].update(ord=999),
            lambda r: r["body"]["body"]["alts"][1]["con"]["lit"].update(type="word"),
            lambda r: r["body"]["body"]["alts"][0]["rhs"]["scrut"]["op"].update(name="-#"),
            lambda r: r["body"]["body"]["alts"][1]["rhs"]["scrut"]["args"].reverse(),
            lambda r: r["body"]["body"]["alts"][0]["rhs"]["alts"][0]["rhs"]["fun"].update(ord=8),
            lambda r: r["body"]["body"]["alts"][0]["rhs"]["alts"][0]["rhs"]["args"].clear(),
            lambda r: r["body"]["body"]["alts"][0]["rhs"]["alts"][0]["rhs"]["args"][0]["var"].update(name="y"),
            lambda r: r["body"]["body"]["alts"][1]["rhs"]["binder"].update(
                id=r["body"]["body"]["alts"][0]["rhs"]["binder"]["id"]),
        ):
            with self.subTest(change=change):
                self.refuse_source(change)

    def test_full_identity_optional_ordinal_and_consistent_rename(self):
        for ordinal in (None, 0, 2147483647):
            document = _sample_document()
            ident = document["bindings"][0]["binds"][0]["binder"]["id"]
            ident.pop("ord", None)
            if ordinal is not None:
                ident["ord"] = ordinal
            document["bindings"][2]["binds"][0]["rhs"]["body"]["args"] = [_var(ident)]
            result = _check_receipt(self, CASE, self.archive(document=document), self.source)
            self.assertEqual(result["identity"], ident)
            with self.assertRaises(AssertionError):
                _check_receipt(self, CASE, self.archive(document=document,
                    link_change=lambda l: l["bindings"][0]["id"].update(ord=9)), self.source)
        document = _sample_document()
        raw = document["bindings"][0]["binds"][0]["rhs"]
        before = canonical.render(raw["body"]["binds"][0]["binder"]["id"])
        # Rename every exact local join occurrence, not just its short name.
        def rename(value):
            if isinstance(value, list):
                for item in value:
                    rename(item)
            elif isinstance(value, dict):
                if canonical.render(value) == before:
                    value["name"] = "anotherJoin"
                else:
                    for item in value.values():
                        rename(item)
        rename(raw)
        _check_receipt(self, CASE, self.archive(document=document), self.source)

    def test_all_top_collisions_recursion_canonical_and_reachability(self):
        for change in (
            lambda d: d["bindings"][0].update(rec=True),
            lambda d: d["bindings"].append(copy.deepcopy(d["bindings"][0])),
            lambda d: d["bindings"].append({"kind": "string", "bytes": "00",
                "binder": copy.deepcopy(d["bindings"][0]["binds"][0]["binder"])}),
            lambda d: d["bindings"][2]["binds"][0]["rhs"]["body"].update(args=[]),
        ):
            document = _sample_document()
            change(document)
            with self.subTest(change=change), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, CASE, self.archive(document=document), self.source)
        for raw in (b' {}', canonical.render(_sample_document()) + b'\n'):
            with self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, CASE, self.archive(raw_document=raw), self.source)
        document = _sample_document()
        collision = copy.deepcopy(document["bindings"][0])
        collision["binds"][0]["binder"]["id"]["ord"] = 999
        collision["binds"][0]["rhs"]["body"] = {"e": "lit", "lit": _literal(0)}
        document["bindings"].append(collision)
        # Distinct full IDs, only one JOIN shape, but ambiguous old four-field
        # worker projection must still refuse instead of guessing its ordinal.
        self.assertEqual(len(_candidates(document)), 1)
        with self.assertRaises(AssertionError):
            _check_receipt(self, CASE, self.archive(document=document), self.source)

    def test_rehashed_exact_wire_gate_banks_slots_and_targets(self):
        changes = [lambda p: p["admission"].update(gate="native-plan-v1.1"),
                   lambda p: p["slots"].pop(), lambda p: p["method"].update(name="b023"),
                   lambda p: p["method"].update(owner="hs/other/Main"),
                   lambda p: p["limits"].update(max_instructions=65)]
        for index, field, value in ((8, "value", 0), (14, "target", "join"), (18, "slot", 4),
                                   (25, "target", "negative"), (27, "slot", 2), (28, "slot", 2),
                                   (30, "slot", 6), (36, "value", 0)):
            changes.append(lambda p, i=index, k=field, v=value: p["code"][i].update({k: v}))
        changes.append(lambda p: p["code"][26].update(initialized=[0, 1, 2, 4]))
        for change in changes:
            with self.subTest(change=change), self.assertRaises((AssertionError, ValueError)):
                _check_receipt(self, CASE, self.archive(plan_change=change), self.source)
        def swapped(p):
            p["code"][27], p["code"][28] = p["code"][28], p["code"][27]
        with self.assertRaises(AssertionError):
            _check_receipt(self, CASE, self.archive(plan_change=swapped), self.source)
        # That final addition commutes: this is ONLY an exact-wire witness.
        swapped_code = _expected_code()
        swapped_code[27], swapped_code[28] = swapped_code[28], swapped_code[27]
        self.assertEqual(_physical_result(swapped_code, 2, 7)[0], _reference(2, 7))

    def test_receipt_link_entry_class_and_launcher_mutants(self):
        for keyword, change in (
            ("receipt_change", lambda r: r.update(class_sha256="0" * 64)),
            ("receipt_change", lambda r: r.update(source_sha256="0" * 64)),
            ("link_change", lambda l: l["bindings"][0].update(arity=1)),
            ("link_change", lambda l: l["bindings"][0].update(label=24)),
            ("link_change", lambda l: l["bindings"][0].update(arg_reps=["int", "word"])),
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
        with self.assertRaises(AssertionError):
            _check_receipt(self, CASE, self.archive(extra=((PLAN_PATH, b"{}"),)), self.source)


class JoinModelChecks(unittest.TestCase):
    def test_independent_source_arithmetic_and_physical_bounds(self):
        edges = (-9223372036854775808, -9223372036854775807, -42, -1, 0, 1, 7,
                 9223372036854775806, 9223372036854775807)
        pairs = INPUTS + tuple((x, y) for x in edges for y in edges)
        for x, y in pairs:
            actual, peak = _physical_result(_expected_code(), x, y)
            self.assertEqual(actual, _reference(x, y))
            self.assertEqual(peak, 4)
        self.assertEqual(_reference(-9223372036854775808, -1), 9223372036854775806)
        self.assertEqual(_reference(9223372036854775807, 1), -9223372036854775807)
        self.assertEqual(max(slot["start"] + slot["cat"] for slot in SLOTS), 10)

    def test_meaningful_capture_branch_store_and_initialization_mutants(self):
        for index, key, value, pair in ((14, "op", "ifeq", (-1, 7)),
                                       (17, "op", "lsub", (0, 7)),
                                       (23, "op", "ladd", (-1, 7)),
                                       (28, "slot", 2, (2, 7))):
            code = _expected_code()
            code[index][key] = value
            self.assertNotEqual(_physical_result(code, *pair)[0], _reference(*pair))
        for index, key, value in ((18, "slot", 4), (25, "target", "negative"),
                                  (26, "initialized", [0, 1, 2, 4]), (30, "slot", 6), (36, "value", 0)):
            code = _expected_code()
            code[index][key] = value
            with self.subTest(index=index), self.assertRaises((ValueError, KeyError)):
                _physical_result(code, 0 if index == 18 else -1, 7)

    def test_raw_outputs_no_normalization_or_partial_observations(self):
        good = b"".join(f"{_reference(*pair)}\n".encode() for pair in INPUTS)
        _check_exact(self, CASE, good)
        for bad in (good[:-1], good + b"\n", good.replace(b"\n", b"\r\n"),
                    b"+1\n" + good.split(b"\n", 1)[1], good.replace(b"1\n", b"01\n", 1),
                    b"9223372036854775808\n" + good.split(b"\n", 1)[1],
                    b"0\n" + good.split(b"\n", 1)[1]):
            with self.assertRaises((ValueError, AssertionError)):
                _check_exact(self, CASE, bad)


class JoinFixtureAndReuseChecks(unittest.TestCase):
    def test_frozen_original_source_and_exact_24_pair_pool(self):
        source = _fixture_source(self, CASE).decode("utf-8")
        probes = source.split("probes =\n", 1)[1].split("\n\nmain", 1)[0].strip()
        self.assertEqual(tuple(ast.literal_eval(probes)), INPUTS)
        self.assertEqual(len(INPUTS), 24)
        self.assertIn("{-# NOINLINE rawJoin #-}", source)
        self.assertIn("{-# NOINLINE finish #-}", source)
        self.assertIn("finish z = z +# y", source)
        self.assertIn("1# -> finish (x -# 1#)", source)
        self.assertIn("_ -> finish (x +# 1#)", source)

    def test_reuse_keeps_real_runtime_calls_and_binds_both_sources(self):
        driver = _bound_driver()
        self.assertIs(driver.__code__, runtime._run_case.__code__)
        for name in ("_run_compiler", "_run_native_oracle", "demo", "jvm_sandbox", "plan_mvp"):
            self.assertIs(driver.__globals__[name], runtime._run_case.__globals__[name])
        self.assertIs(driver.__globals__["_check_receipt"], _check_receipt)
        self.assertIs(driver.__globals__["_check_exact"], _check_exact)
        self.assertEqual(runtime.COMPILE_TIMEOUT, 300)
        self.assertEqual(common.demo.RUN_TIMEOUT, 120)
        binding = _family_binding(Path(__file__))
        self.assertEqual(binding["reused_runtime_driver"], common._file_binding(Path(runtime.__file__)))
        _assert_family_bindings(self, {"test": binding})
        changed = copy.deepcopy(binding)
        changed["reused_runtime_driver"]["sha256"] = "0" * 64
        with self.assertRaises(AssertionError):
            _assert_family_bindings(self, {"test": changed})

    def test_absent_admission_skips_before_any_child_or_profile(self):
        with mock.patch.dict(os.environ, {}, clear=True), mock.patch.object(
                common.demo, "run_child", side_effect=AssertionError("child forbidden")) as child:
            with self.assertRaises(unittest.SkipTest):
                _bound_driver()(self, CASE)
            child.assert_not_called()

    def test_actual_driver_cleanup_assertions_reject_fake_residue(self):
        # Execute the reused driver's actual assertion nodes with memory-only
        # observations. No process/snapshot/capture call is executed or faked
        # into the real acceptance path by this separate pure regression.
        parsed = ast.parse(Path(runtime.__file__).read_text())
        function = next(n for n in parsed.body if isinstance(n, ast.FunctionDef) and n.name == "_run_case")
        names = {"delta", "probe_ok", "pids", "assets"}
        checks = [copy.deepcopy(n) for n in ast.walk(function)
                  if isinstance(n, ast.Expr) and isinstance(n.value, ast.Call)
                  and isinstance(n.value.func, ast.Attribute)
                  and n.value.func.attr in ("assertEqual", "assertTrue")
                  and n.value.args and isinstance(n.value.args[0], ast.Name)
                  and n.value.args[0].id in names]
        self.assertEqual(len(checks), 4, "required runtime cleanup checks disappeared")
        code = compile(ast.fix_missing_locations(ast.Module(body=checks, type_ignores=[])),
                       "<actual driver cleanup assertions>", "exec")
        clean = {"test": self, "delta": {"tmp": [], "home": []}, "probe_ok": True,
                 "pids": [], "assets": []}
        exec(code, clean.copy())
        for key, value in (("delta", {"tmp": ["native-assets/leak"], "home": []}),
                           ("delta", {"tmp": [], "home": ["guest-leak"]}),
                           ("probe_ok", False), ("pids", [12345]), ("assets", ["native-assets/leak"])):
            with self.subTest(key=key), self.assertRaises(AssertionError):
                exec(code, {**clean, key: value})


if __name__ == "__main__":
    unittest.main()
