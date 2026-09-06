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

    #: A callable that both names the document's fields and produces bytes is
    #: a binary encoder for the document, whatever it imports and whatever it
    #: NAMES its byte-producing step. Round 16 wrote one over `bytearray`,
    #: `memoryview`, `ord` and `chr`, none of which a name list held.
    BYTES_PRODUCERS = frozenset({
        "to_bytes", "from_bytes", "pack", "unpack", "encode", "decode",
        "tobytes", "frombytes", "dumps", "loads",
    })
    #: Constructors that MAKE a bytes-like object. Asked structurally, as a
    #: call to one of these, not as a name appearing anywhere in the body.
    BYTES_CONSTRUCTORS = frozenset({"bytes", "bytearray", "memoryview"})

    def _named_fields(self, fn: ast.AST) -> set:
        """Which document fields does this callable name?

        Attributes (`b.magic`), bare names (`magic`), AND PARAMETERS. The
        parameter arm was found by this scan's own control: a function
        `def f(magic, headers, records)` that uses only one of them in its
        body names the document just as plainly, but parameters are `ast.arg`
        nodes, so a walk collecting Name and Attribute counted one field and
        the codec fell under the >= 2 threshold.
        """
        names = {n.attr for n in ast.walk(fn) if isinstance(n, ast.Attribute)}
        names |= {n.id for n in ast.walk(fn) if isinstance(n, ast.Name)}
        names |= {n.arg for n in ast.walk(fn) if isinstance(n, ast.arg)}
        # AC10 round 17, HIGH 1b and M2. A field-driven serialiser -- which is
        # how serialisers are actually written -- holds its field names as
        # STRING CONSTANTS and reaches them with getattr, naming zero fields to
        # a walk that reads only identifiers. The sibling shape scan already had
        # `_string_fields` for exactly this, added in round 13 when
        # namedtuple("B", "magic headers records") passed; it was not reused
        # here. And `ast.keyword` is not `ast.arg`, so Bundle(magic=..., ...) --
        # the most legible way to build the document -- also named nothing.
        names |= {n.value for n in ast.walk(fn)
                  if isinstance(n, ast.Constant) and isinstance(n.value, str)}
        names |= {n.arg for n in ast.walk(fn)
                  if isinstance(n, ast.keyword) and n.arg}
        return self.DOCUMENT_FIELDS & names

    def _produces_bytes(self, fn: ast.AST) -> bool:
        """Does this callable construct a bytes-like object?

        Three independent reasons, so that defeating one is not enough:
        a `b"..."` literal; a CALL to a bytes-like constructor; or a name
        from the serialiser vocabulary. The second is the one that does not
        depend on guessing what the author called their step.
        """
        for n in ast.walk(fn):
            if isinstance(n, ast.Constant) and isinstance(n.value, bytes):
                return True
            if isinstance(n, ast.Call):
                # AC10 round 17, HIGH 1. This read only the ATTRIBUTE half, so
                # `bytes.fromhex(...)` resolved to "fromhex" while the literal
                # identifier `bytes` sat unread in the value half -- collected
                # by the vocabulary arm below and compared against a set that
                # does not contain it. The constructor's own name was in the
                # source, and every one of the four arms looked past it.
                f = n.func
                who = {f.id} if isinstance(f, ast.Name) else set()
                if isinstance(f, ast.Attribute):
                    who = {f.attr}
                    if isinstance(f.value, ast.Name):
                        who.add(f.value.id)
                if who & self.BYTES_CONSTRUCTORS:
                    return True
        # `json.dumps` and `json.loads` are TEXT in Python 3 -- dumps returns
        # str. The vocabulary holds "dumps"/"loads" for pickle and marshal,
        # which are bytes. Reading only the attribute half conflated them, and
        # `schema.py:generate`, annotated `-> str` and returning
        # `json.dumps(...)`, was flagged as a binary encoder. Same value-half
        # blindness as round 17's HIGH 1, in the opposite direction.
        TEXT_QUALIFIED = {("json", "dumps"), ("json", "loads")}
        names = {n.id for n in ast.walk(fn) if isinstance(n, ast.Name)}
        for n in ast.walk(fn):
            if isinstance(n, ast.Attribute):
                qual = n.value.id if isinstance(n.value, ast.Name) else None
                if (qual, n.attr) not in TEXT_QUALIFIED:
                    names.add(n.attr)
        if names & self.BYTES_PRODUCERS:
            return True
        ret = getattr(fn, "returns", None)
        return isinstance(ret, ast.Name) and ret.id in self.BYTES_CONSTRUCTORS

    def test_no_function_ENCODES_the_document_to_bytes(self) -> None:
        """AC10 round 16, HIGH 1 and HIGH 2 -- the predicate, twice.

        Round 15 replaced an import allowlist with a predicate. Round 16 beat
        the predicate two ways, and each needs its own repair.

        HIGH 1: `produces_bytes` was a TEN-NAME VOCABULARY. A working codec
        built from `bytearray`, `bytes(...)`, `memoryview`, `ord` and `chr`,
        with its magic written `bytearray([0x4A, ...])` so no `b"..."` literal
        appeared, named none of the ten and SURVIVED -- round-tripping 1462
        bytes through an eighth CLI subcommand. An enumerated name list is the
        instrument this file's own history says failed at the import dimension;
        it failed again one layer in. So bytes production is now asked
        STRUCTURALLY: a call to a bytes-like CONSTRUCTOR, which a codec cannot
        avoid making, whatever it calls its function.

        HIGH 2: the walk visited `FunctionDef` and `AsyncFunctionDef`. A
        module-level `emit = lambda b: ...` using `to_bytes`, `.encode` AND
        bytes literals over all three document fields -- every ingredient the
        predicate looks for -- was INVISIBLE, because `ast.Lambda` is neither
        node type. Round 12 found this exact blind spot at the entry-point scan
        and closed it there; the scan added in round 15 reintroduced it. The
        class repaired at one instance. `Lambda` is walked here now.

        Bound, unchanged and restated: this catches a callable that does BOTH
        in one place. A codec split across two callables, one assembling fields
        and another turning a list into bytes, still evades it.
        """
        CALLABLE = (ast.FunctionDef, ast.AsyncFunctionDef, ast.Lambda)
        offenders: list[str] = []
        for q in _scanned_sources():
            tree = ast.parse(q.read_text(encoding="utf-8"))
            # AC10 round 17, HIGH 1b, second half. Hoisting the field table to
            # MODULE level put it outside every function body, so a per-callable
            # walk saw `for k in SCHEMA` and no field names at all. A serialiser
            # driven by a table declared beside it is still a serialiser, so the
            # module's own string constants count toward the callables in it.
            module_fields = self.DOCUMENT_FIELDS & {
                n.value for n in ast.walk(tree)
                if isinstance(n, ast.Constant) and isinstance(n.value, str)}
            for fn in (n for n in ast.walk(tree) if isinstance(n, CALLABLE)):
                named = self._named_fields(fn) | module_fields
                if len(named) >= 2 and self._produces_bytes(fn):
                    who = getattr(fn, "name", "<lambda>")
                    offenders.append(f"{q.name}:{who}")

        self.assertEqual(
            offenders, [],
            "a callable names the document's fields and produces bytes; R1.6 "
            "says v1 defines no binary encoding, and the import allowlist "
            "beside this check cannot see a codec written by hand:\n"
            + "\n".join(offenders))

    def test_the_bytes_ENCODER_scan_can_actually_fire(self) -> None:
        """AC10 round 16, M3 -- the only scan in this file with no control.

        Its three siblings each assert the scan finds a known instance, on the
        stated ground that a green over zero positive observations is not
        evidence. The scan written to close round 15's HIGH had none: it
        asserted an empty list against a predicate never shown to match
        anything. Round 16's `bin_bytearray` SURVIVED it, and a green that
        cannot be distinguished from a broken predicate is why that matters.

        So: three synthetic encoders, one per reason `_produces_bytes` fires,
        plus a lambda for the node type round 16 walked past. Each MUST be
        caught. And a negative -- a function naming the fields that produces
        no bytes at all -- which must NOT be, so this cannot pass by simply
        returning True.
        """
        must_catch = {
            "literal": "def f(magic, headers, records):\n    return b'JSTGBIN' + magic\n",
            "constructor": ("def f(magic, headers, records):\n"
                            "    out = bytearray([0x4A])\n"
                            "    return out\n"),
            "vocabulary": ("def f(magic, headers, records):\n"
                           "    return magic.encode('utf-8') + headers\n"),
            "lambda": "f = lambda magic, headers, records: bytearray([0x4A, len(records)])\n",
            "annotation": ("def f(magic, headers, records) -> bytes:\n"
                           "    return magic + headers\n"),
        }
        CALLABLE = (ast.FunctionDef, ast.AsyncFunctionDef, ast.Lambda)
        for why, src in must_catch.items():
            with self.subTest(reason=why):
                fns = [n for n in ast.walk(ast.parse(src)) if isinstance(n, CALLABLE)]
                self.assertTrue(fns, f"{why}: parsed no callable at all")
                hit = [f for f in fns
                       if self._produces_bytes(f) and len(self._named_fields(f)) >= 2]
                self.assertTrue(
                    hit, f"the scan MISSES a {why} encoder -- its green is "
                         "a claim over zero positive observations")

        clean = ("def f(magic, headers, records):\n"
                 "    return '\\n'.join([magic, headers, records])\n")
        fn = next(n for n in ast.walk(ast.parse(clean)) if isinstance(n, CALLABLE))
        self.assertFalse(
            self._produces_bytes(fn),
            "the predicate fires on a function that produces only TEXT, so a "
            "green from it would mean nothing")


    #: AC10 round 17. Every R1.6 evasion in rounds 16 and 17 -- nine of them,
    #: across two rounds -- was a NEW MODULE placed under `patches/ghc/`:
    #: binfmt.py, altmodel.py, wirelambda.py and six more. Each was caught only
    #: if some predicate recognised its spelling, and each round found a
    #: spelling the predicate did not know: `bytearray`, then `bytes.fromhex`,
    #: then an alias, then a field table, then `dict(` instead of `{`.
    #:
    #: The instrument that keeps failing is the ENUMERATED SET -- of names, of
    #: constructors, of node types. `features.py`'s own module docstring records
    #: that a name list failed three times in Goal 0002 and was replaced by an
    #: ALLOWLIST each time. This is that replacement.
    #:
    #: A new module under the adapter subtree is a finding until someone adds it
    #: here deliberately. That is spelling-independent: it does not matter what
    #: the codec calls its bytes step, because the file it lives in is new.
    #:
    #: BOUND, stated because it is the whole limit of this check: it catches a
    #: NEW FILE. A codec added inside an already-listed module -- canonical.py,
    #: cli.py -- is invisible here, and the predicate scans below remain the
    #: only thing looking for that. Nor does it cover `scripts/`, `nix/` or
    #: `spikes/`, which are active development areas where a pinned file set
    #: would be red every week; the predicate scans still cover those.
    ADAPTER_MODULES = frozenset({
        "patches/ghc/ac8_more_plugins_rerun.py",
        "patches/ghc/ac8_plugin_rerun.py",
        "patches/ghc/ac8_rerun.py",
        "patches/ghc/rerun_criteria.py",
        "patches/ghc/adapter/ac4_rerun.py",
        "patches/ghc/adapter/bundle.py",
        "patches/ghc/adapter/refuse.py",
        "patches/ghc/identity/boundary.py",
        "patches/ghc/identity/identity.py",
        "patches/ghc/jstg/canonical.py",
        "patches/ghc/jstg/cli.py",
        "patches/ghc/jstg/features.py",
        "patches/ghc/jstg/schema.py",
        "patches/ghc/jstg/validate.py",
        "patches/ghc/jstg/view.py",
        "patches/ghc/sentinel/observe.py",
    })

    def test_no_MODULE_appears_under_the_adapter_without_being_declared(self) -> None:
        """AC10 round 17 -- the structural answer to nine spelling evasions.

        Rounds 11-17 each extended an enumeration and were beaten by the next
        member of it. Round 17 said so plainly: "a repair that extends one more
        enumeration should be expected to fail round 18." So this does not
        enumerate what a codec looks like. It declares what may EXIST.

        Both directions. An undeclared module is a second implementation until
        someone says otherwise; a declared module that has vanished is a stale
        entry that would silently shrink the guarded set.
        """
        here = HERE.parents[2]
        found = {
            str(q.relative_to(here))
            for q in (here / "patches" / "ghc").rglob("*.py")
            if not q.name.startswith("test_")
        }
        self.assertGreater(
            len(found), 8,
            "the walk found almost nothing; a guard over an empty set passes "
            "while protecting nothing")
        self.assertEqual(
            found - self.ADAPTER_MODULES, set(),
            "a module exists under patches/ghc/ that is not declared. R1.6 says "
            "there is exactly ONE semantic model and v1 defines no binary "
            "encoding. If this module is legitimate, add it to ADAPTER_MODULES "
            "in the same commit that introduces it, and say in the message what "
            "it carries:\n  " + "\n  ".join(sorted(found - self.ADAPTER_MODULES)))
        self.assertEqual(
            self.ADAPTER_MODULES - found, set(),
            "ADAPTER_MODULES names a module that no longer exists; a stale "
            "entry shrinks the set this guards without anyone noticing")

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
