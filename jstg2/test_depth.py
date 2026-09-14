# SPDX-License-Identifier: Apache-2.0
"""Nesting depth does not change the verdict, and the per-node structure walk
agrees with validating the whole document against the schema."""

import pathlib
import sys
import unittest

ROOT = pathlib.Path(__file__).resolve().parent.parent
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

from jstg2 import canonical, header  # noqa: E402
from jstg2 import validate as V  # noqa: E402

FIXTURES = ROOT / "jstg2" / "fixtures"
DEPTH = 3000  # the default recursion limit fails near 100 nested cases


def deep_document(depth, leaf):
    """pos.C5Unar-O1.json with depth nested cases c#0 .. c#(depth-1) inside pickSum."""
    doc = canonical.parse((FIXTURES / "pos.C5Unar-O1.json").read_bytes())
    pick = next(b for item in doc["bindings"] for b in item.get("binds", []) if b["binder"]["id"]["name"] == "pickSum")
    body = leaf
    for k in range(depth):
        body = {
            "alt_type": {"rep": "int", "t": "prim"},
            "alts": [{"binders": [], "con": {"c": "default"}, "rhs": body}],
            "binder": {"id": {"entity": "binding", "name": "c", "ns": "v", "ord": depth - 1 - k}, "reps": ["int"]},
            "e": "case",
            "scrut": {"e": "lit", "lit": {"l": "number", "type": "int", "value": "1"}},
        }
    pick["rhs"]["body"]["alts"][1]["rhs"] = body
    return canonical.render(doc)


def use(ordinal):
    return {"args": [], "e": "app", "fun": {"entity": "binding", "name": "c", "ns": "v", "ord": ordinal}}


class Depth(unittest.TestCase):
    def test_deep_document_is_valid(self):
        """The innermost case binder is in scope at the bottom."""
        self.assertEqual(V.validate(deep_document(DEPTH, use(DEPTH - 1))), [])

    def test_deep_out_of_scope_use_is_refused(self):
        findings = V.validate(deep_document(DEPTH, use(DEPTH)))
        self.assertEqual([f.rule for f in findings], ["V4.1"])
        self.assertGreater(findings[0].path.count("/alts/0/rhs"), DEPTH - 1)

    def test_deep_structure_failure_is_attributed(self):
        leaf = {"e": "lit", "lit": {"l": "number", "type": "int", "value": "01"}}
        self.assertEqual([f.rule for f in V.validate(deep_document(DEPTH, leaf))], ["V7.2"])

    def test_deep_non_canonical_object_is_v1_1(self):
        self.assertEqual([f.rule for f in V.validate(deep_document(DEPTH, use(DEPTH - 1)) + b"\n")], ["V1.1"])

    def test_recursion_limit_is_restored(self):
        before = sys.getrecursionlimit()
        V.validate(deep_document(10, use(9)))
        self.assertEqual(sys.getrecursionlimit(), before)


class StructureAgreesWithSchema(unittest.TestCase):
    def test_walk_and_whole_schema_agree_on_every_fixture(self):
        counts = {True: 0, False: 0}
        for path in sorted(FIXTURES.iterdir()):
            if not path.is_file() or path.name in ("INDEX.json", "PROVENANCE.json"):
                continue
            try:
                doc = canonical.parse(path.read_bytes())
            except canonical.CanonicalError:
                continue
            if not isinstance(doc, dict) or header.top_level(doc):
                continue
            findings = []
            V._Structure(findings).document(doc)
            whole = V.schema().full.is_valid(doc)
            with self.subTest(fixture=path.name):
                self.assertEqual(not findings, whole, findings[:3])
            counts[whole] += 1
        self.assertGreaterEqual(counts[True], 60)  # positives and semantic negatives
        self.assertGreaterEqual(counts[False], 30)  # structural negatives


if __name__ == "__main__":
    unittest.main()
