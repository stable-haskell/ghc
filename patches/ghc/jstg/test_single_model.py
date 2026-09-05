#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0003 AC9: no binary encoding, and no hidden secondary semantic model.

Spec R1.6. This is the criterion easiest to satisfy by assertion and hardest
to satisfy honestly, so it is checked mechanically: a second model would be a
second dataclass carrying document meaning, and a binary encoding would be an
import of a binary serialiser or a bytes-producing writer.

Goal 0002 had a "canonical" bundle that hashed a template plus a name list for
two days. Nobody asserted it was wrong; a test asked what it actually encoded.
"""
from __future__ import annotations

import ast
import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))

#: 2026-09-06 periodic review M4. This was a hand-written list of filenames,
#: so adding `second_model.py` carrying its own @dataclass document and its
#: own parse() satisfied the very criterion that exists to forbid it -- the
#: reviewer verified the suite stayed green. Scanning the directory puts a new
#: module under the rule the moment it exists, not when someone remembers.
MODULES = tuple(sorted(
    p.name for p in HERE.glob("*.py") if not p.name.startswith("test_")))

#: Anything that serialises to or from bytes without going through the text
#: grammar in the spec.
BINARY_SERIALISERS = {"pickle", "marshal", "struct", "shelve", "cbor2",
                      "msgpack", "protobuf", "capnp", "flatbuffers"}


class SingleModelTests(unittest.TestCase):
    def _tree(self, name: str) -> ast.Module:
        return ast.parse((HERE / name).read_text(encoding="utf-8"))

    def test_no_binary_serialiser_is_imported(self) -> None:
        for name in MODULES:
            for node in ast.walk(self._tree(name)):
                mods = []
                if isinstance(node, ast.Import):
                    mods = [a.name.split(".")[0] for a in node.names]
                elif isinstance(node, ast.ImportFrom) and node.module:
                    mods = [node.module.split(".")[0]]
                for m in mods:
                    self.assertNotIn(
                        m, BINARY_SERIALISERS,
                        f"{name} imports binary serialiser {m!r}; R1.6 "
                        "forbids a binary encoding in v1")

    def test_exactly_one_dataclass_carries_document_meaning(self) -> None:
        """A second model with independent meaning is what R1.6 forbids.

        Result/Error/Verdict/FuzzResult are OUTCOMES of reading the model,
        not alternative representations of the document, so they are named
        here explicitly rather than counted.
        """
        outcomes = {"Result", "Error", "Verdict", "FuzzResult"}
        carriers = []
        for name in MODULES:
            for node in ast.walk(self._tree(name)):
                if not isinstance(node, ast.ClassDef):
                    continue
                is_dc = any(
                    (isinstance(d, ast.Name) and d.id == "dataclass")
                    or (isinstance(d, ast.Call) and isinstance(d.func, ast.Name)
                        and d.func.id == "dataclass")
                    for d in node.decorator_list)
                if is_dc and node.name not in outcomes:
                    carriers.append(f"{name}:{node.name}")
        self.assertEqual(
            carriers, ["canonical.py:Bundle"],
            f"expected exactly one document model; found {carriers}")

    def test_the_writer_produces_text_not_bytes(self) -> None:
        import canonical
        b = canonical.Bundle(magic="M", headers=(("k", "v"),),
                             records=(("r", ("a",)),))
        self.assertIsInstance(canonical.write(b), str)

    def test_no_module_defines_a_second_parse(self) -> None:
        """One entry point into the model. Two would drift."""
        parsers = []
        for name in MODULES:
            for node in ast.walk(self._tree(name)):
                if isinstance(node, ast.FunctionDef) and node.name == "parse":
                    parsers.append(f"{name}:{node.name}")
        self.assertEqual(parsers, ["canonical.py:parse"], parsers)


if __name__ == "__main__":
    unittest.main()
