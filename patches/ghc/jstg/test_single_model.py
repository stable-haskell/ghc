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

    def test_a_dataclass_cannot_hide_behind_an_alias_or_attribute(self) -> None:
        """AC10 round 11, MEDIUM 2 -- the detector matched a literal name.

        `test_exactly_one_dataclass_carries_document_meaning` recognises only
        `@dataclass` and `@dataclass(...)` as ast.Name. Measured: adding a
        second document dataclass spelled `@dataclasses.dataclass(frozen=True)`
        SURVIVES the whole gate, and so does an aliased
        `from dataclasses import dataclass as _dc` with `@_dc(...)`. The plain
        spelling is correctly killed, so the rule is enforced for the way
        someone writes it by accident and not for the way someone would write
        it deliberately.

        The FILE dimension of this rule was already hardened once, when a
        hand-written module list let a new file carry its own model (periodic
        review M4, list -> glob). The DECORATOR dimension was left. This is the
        same class at a second dimension.

        Rather than edit the existing detector, this resolves decorators
        through each module's own import table, so `dataclasses.dataclass`,
        `import dataclasses as dc` and `from dataclasses import dataclass as _dc`
        are all the same thing to it.
        """
        offenders: list[str] = []
        for name in MODULES:
            tree = self._tree(name)

            # Names bound to dataclasses.dataclass in THIS module.
            aliases: set[str] = set()
            modules_named_dataclasses: set[str] = {"dataclasses"}
            for node in ast.walk(tree):
                if isinstance(node, ast.ImportFrom) and node.module == "dataclasses":
                    for a in node.names:
                        if a.name == "dataclass":
                            aliases.add(a.asname or a.name)
                elif isinstance(node, ast.Import):
                    for a in node.names:
                        if a.name == "dataclasses":
                            modules_named_dataclasses.add(a.asname or a.name)

            for node in ast.walk(tree):
                if not isinstance(node, ast.ClassDef):
                    continue
                for dec in node.decorator_list:
                    target = dec.func if isinstance(dec, ast.Call) else dec
                    hit = (
                        (isinstance(target, ast.Name) and target.id in aliases)
                        or (isinstance(target, ast.Attribute)
                            and target.attr == "dataclass"
                            and isinstance(target.value, ast.Name)
                            and target.value.id in modules_named_dataclasses)
                    )
                    # Same exemption the sibling test uses: Result / Error /
                    # Verdict / FuzzResult are OUTCOMES of reading the model,
                    # not alternative representations of the document.
                    if hit and node.name not in {"Result", "Error", "Verdict",
                                                 "FuzzResult"}:
                        offenders.append(f"{name}:{node.name}")

        # Control: a resolver that recognised nothing would report no
        # offenders and pass. The tree HAS exactly one document dataclass --
        # canonical.Bundle -- so seeing zero means the scan is broken, not
        # that the tree is clean.
        self.assertTrue(
            offenders,
            "the decorator resolver found NO dataclass at all; canonical.Bundle "
            "exists, so this scan is broken rather than the tree being clean")
        self.assertEqual(
            sorted(offenders), ["canonical.py:Bundle"],
            "a second dataclass carries document meaning; R1.6 allows exactly "
            "one semantic model, however the decorator is spelled")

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
