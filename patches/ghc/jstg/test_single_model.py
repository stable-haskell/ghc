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
import re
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
#: AC10 round 14, MEDIUM 4. THREE scans in this file had three different
#: scopes: the binary-serialiser scan globbed jstg only, the entry-point scan
#: one directory level, and the shape scan rglob'd patches/ghc. Each was
#: widened separately, in a different round, after a reviewer walked past it.
#: One list, used by all three, so a widening happens once and cannot drift
#: apart again.
#:
#: Test modules are excluded deliberately and that is a stated bound: a test
#: MUST be able to construct a bundle, so a second model hidden in a test file
#: is not caught here. `scripts/` is included because round 14 put a working
#: second model there and nothing looked.
def _scanned_sources() -> list[Path]:
    # AC10 round 15, MEDIUM -- the file dimension for the FOURTH time. 50
    # files were scanned and 308 were not: spikes/ and nix/ hold product code
    # and were invisible.
    #
    # oracle/ is deliberately NOT scanned, and that is a boundary rather than
    # an oversight: it is 741 files of CAPTURED EVIDENCE -- dumps, measurement
    # JSON, frozen artefacts -- not code this goal ships. A second model there
    # would be a record of one, not an implementation of one.
    root = HERE.parents[2]
    roots = [HERE.parents[0], root / "scripts", root / "spikes", root / "nix"]
    out: list[Path] = []
    for r in roots:
        if r.is_dir():
            out += [q for q in sorted(r.rglob("*.py"))
                    if not q.name.startswith("test_")]
    return out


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
        srcs = _scanned_sources()
        self.assertGreater(len(srcs), 8, "the scan found too few modules")
        for q in srcs:
            name = str(q)
            for node in ast.walk(ast.parse(q.read_text(encoding="utf-8"))):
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

    @staticmethod
    def _string_fields(node: ast.AST) -> set[str]:
        """Field names in a node's string constants and dict keys.

        A field list is written at least four ways: separate constants
        ["magic", "headers"], one space-separated string "magic headers", one
        comma-separated string, and TypedDict's dict keys. Splitting on
        whitespace and commas covers all four, which is why round 13's
        namedtuple evasion worked -- the old check compared whole constants.
        """
        out: set[str] = set()
        for c in ast.walk(node):
            if isinstance(c, ast.Constant) and isinstance(c.value, str):
                out |= {p for p in re.split(r"[\s,]+", c.value) if p}
        return out

    #: The document's own field signature. A second model is a second thing
    #: carrying these, however it is spelled.
    DOCUMENT_FIELDS = frozenset({"magic", "headers", "records"})

    def test_a_second_document_model_is_caught_BY_SHAPE_not_by_spelling(self) -> None:
        """AC10 round 12, MEDIUM -- eleven of fourteen evasions survived.

        The decorator resolver closed three spellings. Round 12 then walked
        past it eleven ways: `dataclasses.make_dataclass(...)`, which produces
        no ClassDef to inspect at all; `class Bundle2(NamedTuple)` and a plain
        class with `__slots__`, which are second models that are not
        dataclasses; a decorator bound by assignment (`_model = dataclass`)
        or returned by a function; and a second dataclass simply NAMED
        `Verdict`, which the exemption list waves through by spelling.

        That is three dimensions of one class -- the file dimension was
        hardened once (list to glob), the decorator-spelling dimension once
        (round 11), and this is the declaration-form dimension. Enumerating
        forms will not end: a fourth spelling always exists.

        So this asks a different question. Not "is it decorated like a model"
        but "does it CARRY the document" -- magic, headers and records
        together. A NamedTuple with those three fields is a second semantic
        model whatever syntax declared it, and `canonical.Bundle` is the one
        thing allowed to have them.

        Bound, stated because it is real: this catches a second model that
        carries the document's OWN field names. Renaming the fields evades it,
        and no syntactic check can be complete here. It removes the eleven
        forms round 12 demonstrated, and does not make R1.6 unfalsifiable.
        """
        # Scope is WIDER than MODULES on purpose. Round 12's E14 put a second
        # model in patches/ghc/adapter/, outside this package, and the scan
        # never looked. A semantic model does not become permissible by living
        # one directory away.
        # AC10 round 13, MEDIUM 1. `glob("*/*.py")` is exactly one directory
        # deep, so a model in patches/ghc/legacy_model.py (one above) or in
        # patches/ghc/jstg/legacy/model.py (one below) was invisible. That is
        # the file dimension for the THIRD time -- list, then one level, now
        # recursive. rglob ends the sequence.
        sources = _scanned_sources()
        self.assertGreater(len(sources), 8,
                           "the widened scan found too few modules; it is broken")

        offenders: list[str] = []
        for q in sources:
            name = q.name
            tree = ast.parse(q.read_text(encoding="utf-8"))

            for node in ast.walk(tree):
                # (a) any class carrying the document, by ANNOTATION or by
                #     __slots__. Round 13: a __slots__ class with no
                #     annotations survived, and my own commit claimed that
                #     form was killed -- the variant verified had annotations
                #     and died through this arm, not through __slots__.
                if isinstance(node, ast.ClassDef):
                    fields = {
                        t.target.id for t in node.body
                        if isinstance(t, ast.AnnAssign)
                        and isinstance(t.target, ast.Name)
                    }
                    for stmt in node.body:
                        # __slots__, and plain class attributes. Round 14:
                        # `class B: magic = ""; headers = (); records = ()`
                        # carries the document with no annotation and no
                        # __slots__, and passed.
                        if isinstance(stmt, ast.Assign):
                            names = [t.id for t in stmt.targets
                                     if isinstance(t, ast.Name)]
                            if "__slots__" in names:
                                fields |= self._string_fields(stmt.value)
                            fields |= {n for n in names if n != "__slots__"}
                        # Fields bound only in __init__ (`self.magic = ...`).
                        # Round 14: nothing in the class body is an AnnAssign.
                        elif isinstance(stmt, (ast.FunctionDef,
                                               ast.AsyncFunctionDef)):
                            for sub in ast.walk(stmt):
                                if isinstance(sub, ast.Assign):
                                    for t in sub.targets:
                                        if (isinstance(t, ast.Attribute)
                                                and isinstance(t.value, ast.Name)
                                                and t.value.id == "self"):
                                            fields.add(t.attr)
                    if self.DOCUMENT_FIELDS <= fields:
                        offenders.append(f"{name}:{node.name}")

                # (b) a model built without any ClassDef, by any of the
                #     constructors that take field names as data. Round 13:
                #     namedtuple("B", "magic headers records") passed because
                #     the fields were ONE space-separated string, and
                #     TypedDict was not in the recognised call set at all.
                # (c) a DICT carrying the document. AC1-AC9 adversarial
                #     review: `{"magic": …, "headers": …, "records": …}` and a
                #     function returning one survived all eight tests -- dict
                #     is not a constructor in the set and ast.Dict was never
                #     scanned. A mapping with those three keys is a second
                #     representation whatever its type.
                elif isinstance(node, ast.Dict):
                    keys = {k.value for k in node.keys
                            if isinstance(k, ast.Constant)
                            and isinstance(k.value, str)}
                    # A JSON SCHEMA naming the document's fields is a
                    # description of the model, not a second one -- schema.py
                    # generates exactly that and test_schema already pins it
                    # against the live modules. Told apart STRUCTURALLY, by
                    # its values being schema objects, rather than by
                    # exempting a filename: exempting by name is the trap that
                    # let a second dataclass through under the name `Verdict`.
                    schema_shaped = bool(node.values) and all(
                        isinstance(v, ast.Dict) for v in node.values)
                    if self.DOCUMENT_FIELDS <= keys and not schema_shaped:
                        offenders.append(f"{q.name}:<dict literal>")

                elif isinstance(node, ast.Call):
                    fn = node.func
                    fname = (fn.attr if isinstance(fn, ast.Attribute)
                             else fn.id if isinstance(fn, ast.Name) else "")
                    # `type("B", (object,), {"magic": ..., ...})` builds a
                    # model with no ClassDef at all. Round 14.
                    if fname in {"make_dataclass", "namedtuple", "NamedTuple",
                                 "TypedDict", "NamedTupleMeta", "type"}:
                        if self.DOCUMENT_FIELDS <= self._string_fields(node):
                            offenders.append(f"{name}:{fname}(...)")

        # Control: canonical.Bundle HAS this shape, so an empty result means
        # the scan is broken rather than the tree being clean. This is the
        # same control the decorator test carries, and it is what stops this
        # from becoming a check that cannot fail.
        self.assertIn(
            "canonical.py:Bundle", offenders,
            "the shape scan did not find canonical.Bundle, which carries "
            "magic/headers/records; the scan is broken, not the tree clean")
        self.assertEqual(
            sorted(offenders), ["canonical.py:Bundle"],
            "a second thing carries the document's fields; R1.6 allows exactly "
            "one semantic model, however it is declared")

    #: A function that both names the document's fields and produces bytes is
    #: a binary encoder for the document, whatever it imports.
    BYTES_PRODUCERS = frozenset({
        "to_bytes", "from_bytes", "pack", "unpack", "encode", "decode",
        "tobytes", "frombytes", "dumps", "loads",
    })

    def test_no_function_ENCODES_the_document_to_bytes(self) -> None:
        """AC10 round 15, HIGH 1 -- the binary half was an import allowlist.

        R1.6 forbids a binary encoding. The check for it asks which MODULES a
        file imports, against a nine-name set. Round 15 wrote a length-prefixed
        `JSTGBIN1` codec that imports only `canonical` -- no pickle, no struct,
        no marshal -- and it SURVIVED, including when wired in as a seventh CLI
        subcommand. Its scope was widened three times across three rounds; its
        PREDICATE was never touched.

        The predicate is the thing. A binary encoder for this document is a
        function that names the document's fields and produces bytes, whatever
        it imports -- `int.to_bytes` and a `b"..."` literal need no import at
        all. So this asks that, and the import allowlist stays beside it: one
        catches a known serialiser arriving, the other catches one written by
        hand.

        Bound: this catches a function that does BOTH in one place. A codec
        split across two functions, one assembling fields and another turning a
        list into bytes, evades it -- as every syntactic check here is bounded,
        and stated so.
        """
        offenders: list[str] = []
        for q in _scanned_sources():
            tree = ast.parse(q.read_text(encoding="utf-8"))
            for fn in (n for n in ast.walk(tree)
                       if isinstance(n, (ast.FunctionDef, ast.AsyncFunctionDef))):
                names = {n.attr for n in ast.walk(fn) if isinstance(n, ast.Attribute)}
                names |= {n.id for n in ast.walk(fn) if isinstance(n, ast.Name)}
                has_bytes_literal = any(
                    isinstance(c, ast.Constant) and isinstance(c.value, bytes)
                    for c in ast.walk(fn))
                produces_bytes = bool(names & self.BYTES_PRODUCERS) or has_bytes_literal
                names_document = len(self.DOCUMENT_FIELDS & names) >= 2
                if produces_bytes and names_document:
                    offenders.append(f"{q.name}:{fn.name}")

        self.assertEqual(
            offenders, [],
            "a function names the document's fields and produces bytes; R1.6 "
            "says v1 defines no binary encoding, and the import allowlist "
            "beside this check cannot see a codec written by hand:\n"
            + "\n".join(offenders))

    def test_the_writer_produces_text_not_bytes(self) -> None:
        import canonical
        b = canonical.Bundle(magic="M", headers=(("k", "v"),),
                             records=(("r", ("a",)),))
        self.assertIsInstance(canonical.write(b), str)

    def test_a_second_ENTRY_POINT_is_caught_however_it_is_bound(self) -> None:
        """AC10 round 12, the parse dimension of the same class.

        `test_no_module_defines_a_second_parse` matches `ast.FunctionDef` with
        `name == "parse"`. Round 12 walked past it twice: `async def parse`
        is an `AsyncFunctionDef`, a different node type, and `parse = _read`
        binds the name by assignment with no function definition at all.
        Both measured surviving the whole gate.

        This is the third time one class has been repaired one dimension at a
        time -- file, decorator spelling, declaration form -- so this closes
        the binding FORM rather than adding two more names to match: any way
        the name `parse` comes to exist in a module counts, whether by `def`,
        `async def`, assignment, or import alias.

        Bound: this catches the NAME. A second entry point called `read_doc`
        evades it, exactly as the shape test's docstring concedes for renamed
        fields. R1.6 is about one semantic model, and no syntactic check
        settles that; this removes the two forms round 12 demonstrated.
        """
        binders: list[str] = []
        sources = _scanned_sources()
        self.assertGreater(len(sources), 8, "the scan found too few modules")

        for q in sources:
            name = q.name
            for node in ast.walk(ast.parse(q.read_text(encoding="utf-8"))):
                if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)):
                    if node.name == "parse":
                        binders.append(f"{name}:def")
                elif isinstance(node, ast.Assign):
                    for t in node.targets:
                        if isinstance(t, ast.Name) and t.id == "parse":
                            binders.append(f"{name}:assign")
                elif isinstance(node, ast.AnnAssign):
                    if isinstance(node.target, ast.Name) and node.target.id == "parse":
                        binders.append(f"{name}:annassign")
                elif isinstance(node, (ast.Import, ast.ImportFrom)):
                    for a in node.names:
                        if (a.asname or a.name.split(".")[-1]) == "parse":
                            binders.append(f"{name}:import")

        # Control: canonical.py DOES define parse, so an empty result means
        # the scan is broken rather than the tree clean.
        self.assertIn("canonical.py:def", binders,
                      "the scan did not find canonical.parse; it is broken")
        self.assertEqual(
            sorted(binders), ["canonical.py:def"],
            "a second entry point named `parse` exists; one model gets one "
            "way in, however the name is bound")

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
