# SPDX-License-Identifier: Apache-2.0
"""Finished-method acceptance: producer scope over vendored captures, carrier refusal contracts.

Leg (a) checks the two vendored JSTG captures against the producer scope
read from native-hs/plan-model/ModuleProduce.hs: every binding classifies
to exactly one handled shape, every app/primop/con call target resolves to
a top-level binding, a declared constructor or a declared external, and
exactly one :Main.main wrapper exists with declaring module Main.

Leg (b) pins the carrier-refusal fixture contracts: each fixture loads with
json.load and contains its expected refusal-triggering shape. The full
refusal validation itself runs in the Haskell FinishedMethodCheck under the
admitted guard; this leg only pins the fixture side of that contract.

Leg (c) checks the two vendored documents are byte-identical to their
PROVENANCE SHAs.

Pure python: unittest, json, hashlib only. No subprocess, no network, no exec.
"""
from __future__ import annotations

import hashlib
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIX = ROOT / "tests" / "e2e" / "fixtures-finished-method"
HELLO = FIX / "hello-main.jstg.json"
INT = FIX / "int-main.jstg.json"
REFUSALS = FIX / "carrier-refusals"

HELLO_SHA256 = "59f0943124b6b91b889c9f42f55036503ce8ff2c9175e27658183824c7f504c5"
INT_SHA256 = "05eb6b0697c3cc84f15cf08bf7e6919d10d9506f25e159a9d170fc30e53b87ea"

# filename -> expected Haskell refusal substring (FinishedMethod.hs).
EXPECTED_REFUSAL = {
    "unknown-op.json": "unknown method op",
    "unlisted-static.json": "unlisted static call",
    "undefined-label.json": "branch to undefined label",
    "duplicate-label.json": "duplicate label",
    "bad-owner.json": "method.owner is not hs/<unit>/<module slash>",
    "bad-descriptor.json": "method.descriptor is not (Lghcjvm/rts/Fiber;)I",
    "slot-out-of-range.json": "slot out of local range",
    "unknown-info-kind.json": "unknown info kind",
}

ADMITTED_STATIC = (
    "ghcjvm.rts.AllocationCharge",
    "chargeAfterSuccess",
    "(Lghcjvm/rts/Fiber;J)V",
)
KNOWN_INFO_KINDS = {"thunk", "return-point", "function"}


def _key(ident):
    return (
        ident.get("entity"),
        ident.get("unit"),
        ident.get("module"),
        ident.get("name"),
        ident.get("ns"),
    )


def _load(path):
    with path.open("r", encoding="utf-8") as stream:
        return json.load(stream)


def _classify(binding_keys, ctor_keys, item):
    """Mirror classifyRhs: exactly one handled shape per top-level binding."""
    if item.get("kind") == "string":
        raw = item.get("bytes")
        if not isinstance(raw, str) or not raw or len(raw) % 2 != 0:
            raise AssertionError("string item without even-length hex bytes")
        try:
            bytes.fromhex(raw)
        except ValueError:
            raise AssertionError("string item bytes are not hex") from None
        return "string"
    if item.get("kind") != "bind" or len(item.get("binds", [])) != 1:
        raise AssertionError("producer supports only singleton bind groups")
    entry = item["binds"][0]
    ident = entry["binder"]["id"]
    rhs = entry["rhs"]
    if rhs.get("kind") == "con":
        if _key(rhs["con"]) not in ctor_keys:
            raise AssertionError("static definition names an undeclared constructor")
        return "static"
    if rhs.get("kind") != "closure":
        raise AssertionError("binding is outside the producer scope")
    result = rhs.get("type_reps")
    if not isinstance(result, list) or not result:
        raise AssertionError("binding lacks compiler-recorded result representations")
    formals = rhs.get("args", [])
    for formal in formals:
        if not isinstance(formal.get("reps"), list):
            raise AssertionError("formal without a representation list")
    if rhs.get("update") == "reentrant" and len(formals) >= 1:
        return "function"
    if rhs.get("update") == "updatable" and rhs.get("ccs") == "caf" and not formals:
        return "caf"
    raise AssertionError("closure kind is outside the producer scope")


def _check_targets(binding_keys, ctor_keys, ext_keys, expr):
    """Mirror headParts/resolveCall: every call target resolves."""
    tag = expr.get("e")
    if tag == "app":
        fun = expr["fun"]
        if not (fun.get("unit") and fun.get("module")):
            raise AssertionError("call target is not a table entry")
        if _key(fun) not in binding_keys and _key(fun) not in ext_keys:
            raise AssertionError("call target names nothing the module provides")
        for arg in expr.get("args", []):
            if "lit" in arg:
                continue
            _check_ref(arg["var"])
    elif tag == "op":
        op = expr["op"]
        if op.get("k") != "primop" or not op.get("name"):
            raise AssertionError("primcall and foreign operations are outside the producer scope")
        if not expr.get("result_reps"):
            raise AssertionError("primop without result representations")
    elif tag == "con":
        if _key(expr["con"]) not in ctor_keys:
            raise AssertionError("block uses an undeclared constructor")
    elif tag == "case":
        _check_targets(binding_keys, ctor_keys, ext_keys, expr["scrut"])
        for alt in expr.get("alts", []):
            _check_targets(binding_keys, ctor_keys, ext_keys, alt["rhs"])
    elif tag == "lit":
        raise AssertionError("literal body is outside the producer scope")
    else:
        raise AssertionError("body is outside the producer scope: %r" % (tag,))


def _check_ref(var):
    if not (var.get("unit") and var.get("module")):
        return


def _producer_scope(doc):
    bindings = doc["bindings"]
    ctor_keys = {_key(c["id"]) for c in doc["constructors"]}
    ext_keys = {_key(e["id"]) for e in doc["externals"]}
    for ext in doc["externals"]:
        if not isinstance(ext.get("reps"), list):
            raise AssertionError("external without declared representations")
    binding_keys = set()
    for item in bindings:
        if item.get("kind") == "bind":
            for entry in item["binds"]:
                binding_keys.add(_key(entry["binder"]["id"]))
    shapes = {}
    for item in bindings:
        shapes[_classify(binding_keys, ctor_keys, item)] = True
    for item in bindings:
        if item.get("kind") != "bind":
            continue
        rhs = item["binds"][0]["rhs"]
        if rhs.get("kind") == "closure":
            _check_targets(binding_keys, ctor_keys, ext_keys, rhs["body"])
    entries = [
        entry["binder"]["id"]
        for item in bindings
        if item.get("kind") == "bind"
        for entry in item["binds"]
        if entry["binder"]["id"].get("module") == ":Main"
        and entry["binder"]["id"].get("name") == "main"
    ]
    if len(entries) != 1:
        raise AssertionError("expected exactly one :Main.main wrapper")
    if entries[0]["module"].lstrip(":") != "Main":
        raise AssertionError("program entry declaring module is not Main")
    return shapes


def _refusal_trigger(name, doc):
    code = doc["code"]
    ops = [op.get("op") for op in code]
    if name == "unknown-op.json":
        return "monitorenter" in ops
    if name == "unlisted-static.json":
        for op in code:
            if op.get("op") == "invokestatic" and (
                op.get("owner"),
                op.get("name"),
                op.get("descriptor"),
            ) != ADMITTED_STATIC:
                return True
        return False
    if name == "undefined-label.json":
        labels = {op["name"] for op in code if op.get("op") == "label"}
        return any(
            op.get("op") == "goto" and op.get("target") not in labels for op in code
        )
    if name == "duplicate-label.json":
        labels = [op["name"] for op in code if op.get("op") == "label"]
        return len(labels) != len(set(labels))
    if name == "bad-owner.json":
        owner = doc.get("owner", "")
        return not (owner.startswith("hs/") and "." not in owner and len(owner) > 3)
    if name == "bad-descriptor.json":
        return doc.get("descriptor") != "(Lghcjvm/rts/Fiber;)I"
    if name == "slot-out-of-range.json":
        return any(
            isinstance(op.get("slot"), int) and not 0 <= op["slot"] <= 65535
            for op in code
        )
    if name == "unknown-info-kind.json":
        return any(
            info.get("kind") not in KNOWN_INFO_KINDS for info in doc.get("infos", [])
        )
    raise AssertionError("no trigger defined for %s" % name)


class FinishedMethodAcceptanceTest(unittest.TestCase):
    def test_producer_scope_hello(self):
        shapes = _producer_scope(_load(HELLO))
        self.assertTrue(shapes)

    def test_producer_scope_int(self):
        shapes = _producer_scope(_load(INT))
        self.assertTrue(shapes)

    def test_carrier_refusal_contracts(self):
        carrier = (
            ROOT / "native-hs" / "plan-model" / "FinishedMethod.hs"
        ).read_text(encoding="utf-8")
        self.assertEqual(set(EXPECTED_REFUSAL), {
            "unknown-op.json",
            "unlisted-static.json",
            "undefined-label.json",
            "duplicate-label.json",
            "bad-owner.json",
            "bad-descriptor.json",
            "slot-out-of-range.json",
            "unknown-info-kind.json",
        })
        for name, substring in EXPECTED_REFUSAL.items():
            with self.subTest(fixture=name):
                doc = _load(REFUSALS / name)
                self.assertLessEqual(len(doc.get("infos", [])), 2)
                self.assertTrue(
                    _refusal_trigger(name, doc),
                    "fixture lacks its refusal-triggering shape",
                )
                self.assertIn(
                    substring,
                    carrier,
                    "expected refusal substring is not a FinishedMethod refusal",
                )

    def test_vendored_bytes_identical(self):
        self.assertEqual(hashlib.sha256(HELLO.read_bytes()).hexdigest(), HELLO_SHA256)
        self.assertEqual(hashlib.sha256(INT.read_bytes()).hexdigest(), INT_SHA256)


if __name__ == "__main__":
    unittest.main()
