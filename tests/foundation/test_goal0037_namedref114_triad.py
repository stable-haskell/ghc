#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Named-ref114 triad for prune entry roots with explicit home units.

Regression: `_entry_root` accepted only unit ``main`` for ``:Main.main``,
so a named home unit (e.g. ``p1-0``) was refused even when the entry
identity, declaring manifest and binding all named that exact unit.
Positive (+): ``p1-0`` (and legacy ``main``) prune when manifest unit ==
binding unit == entry unit and the binding sits in the declaring
manifest. Negative (-): malformed/mismatched/missing units, inexact
identities (ord/parent/wrong fields), wrong declaring module and
duplicate identities all refuse fail-closed with no output. A missing
binding/entry unit is never assumed to be the entry unit. The exact
named-unit grammar is ASCII ``[A-Za-z0-9_][A-Za-z0-9_+.-]*`` (fullmatch):
malformed units refuse even when entry, manifest and binding all name the
same malformed unit. Every explicitly present manifest unit must exactly
equal the entry (and binding) unit, including ``main`` -- no placeholder
exception: an explicit ``u``/other/null manifest unit with entry ``main``
refuses. Sole legacy exception: a declaring manifest may omit its unit
only when the entry unit is ``main``; a missing manifest unit for a named
unit still refuses.
"""
from __future__ import annotations

import copy
import hashlib
import json
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import prune_executable_metadata as prune  # noqa: E402

MISSING = object()
DEFAULT_UNIT = object()


def canon(doc):
    return json.dumps(doc, sort_keys=True, separators=(",", ":")).encode()


def bid(unit, **over):
    ident = {"entity": "binding", "module": ":Main", "name": "main",
             "ns": "v", "unit": unit}
    ident.update(over)
    return ident


def manifest(module, unit, bindings):
    doc = {"format": "ghc-jvm-link", "version": 3,
           "rts_abi": "ghc-jvm-rts-0.4-draft", "module": module,
           "class": f"hs/x/{module.lstrip(':')}", "bindings": bindings,
           "imports": [], "statics": [], "constructors": [], "static_defs": []}
    if unit is not MISSING:
        doc["unit"] = unit
    return doc


def build(unit="p1-0", *, declaring=":Main", manifest_module=":Main",
          manifest_unit=DEFAULT_UNIT, entry_ident=None, root_binding=None,
          extra_docs=(), main_bindings=None):
    if manifest_unit is DEFAULT_UNIT:
        manifest_unit = unit
    helper = {"entity": "binding", "module": "Help", "name": "help",
              "ns": "v", "unit": "u"}
    dead = {"entity": "binding", "module": ":Main", "name": "dead",
            "ns": "v", "unit": unit}
    root = root_binding if root_binding is not None else {
        "id": bid(unit), "kind": "function", "refs": [helper]}
    if main_bindings is None:
        main_bindings = [root, {"id": dead, "kind": "function", "refs": []}]
    docs = [manifest(manifest_module, manifest_unit, main_bindings),
            manifest("Help", "u", [{"id": helper, "kind": "function", "refs": []}])]
    docs.extend(extra_docs)
    entries = {}
    for i, doc in enumerate(docs):
        entries[f"hs/x/doc{i}.link.json"] = canon(doc)
    ident = entry_ident if entry_ident is not None else bid(unit)
    entries["META-INF/ghcjvm/entry.json"] = canon(
        {"declaring_module": declaring, "entry": ident, "io": True, "schema": 1})
    return entries


class NamedRef114Triad(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="namedref114-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.n = 0

    def attempt(self, entries):
        self.n += 1
        src = self.dir / f"p{self.n}.jar"
        dst = self.dir / f"p{self.n}-pruned.jar"
        with zipfile.ZipFile(src, "w") as zf:
            for name, raw in entries.items():
                zf.writestr(name, raw)
        digest = hashlib.sha256(src.read_bytes()).hexdigest()
        return src, dst, lambda: prune.prune_program_jar(
            src, dst, validated_sha256=digest)

    def assert_refused(self, entries):
        _src, dst, run = self.attempt(entries)
        with self.assertRaises(prune.PruneError):
            run()
        self.assertFalse(dst.exists())

    def assert_pruned(self, entries, kept_names):
        _src, dst, run = self.attempt(entries)
        run()
        with zipfile.ZipFile(dst) as zf:
            docs = [json.loads(zf.read(n)) for n in zf.namelist()
                    if n.endswith(".link.json")]
            entry = json.loads(zf.read("META-INF/ghcjvm/entry.json"))
        names = {b["id"]["name"] for d in docs for b in d["bindings"]}
        self.assertEqual(names, kept_names)
        return entry

    # Regression / positives
    def test_regression_named_unit_p1_0_prunes(self):
        entry = self.assert_pruned(build("p1-0"), {"main", "help"})
        self.assertEqual(entry["entry"]["unit"], "p1-0")

    def test_positive_legacy_main_unit_retained(self):
        self.assert_pruned(build("main"), {"main", "help"})

    def test_positive_real_style_declaring_main(self):
        # Real jars spell declaring_module "Main" while the identity
        # module remains ":Main"; the manifest module is "Main".
        self.assert_pruned(
            build("p1-0", declaring="Main", manifest_module="Main"),
            {"main", "help"})

    def test_positive_other_explicit_unit(self):
        self.assert_pruned(build("ghc-internal-0.1"), {"main", "help"})

    # Negatives: unit triple mismatch / missing (never assume).
    def test_negative_unit_triple_mismatch(self):
        cases = {
            "manifest-other": build("p1-0", manifest_unit="other"),
            "entry-other": build("p1-0", entry_ident=bid("other")),
            "binding-other": build("p1-0", root_binding={
                "id": bid("other"), "kind": "function", "refs": []}),
        }
        for label, entries in cases.items():
            with self.subTest(label=label):
                self.assert_refused(entries)

    def test_negative_missing_units_never_assumed(self):
        no_unit_binding = bid("p1-0")
        del no_unit_binding["unit"]
        cases = {
            "manifest-missing": build("p1-0", manifest_unit=MISSING),
            "binding-missing": build("p1-0", root_binding={
                "id": no_unit_binding, "kind": "function", "refs": []}),
            "entry-missing": build("p1-0", entry_ident=no_unit_binding),
        }
        for label, entries in cases.items():
            with self.subTest(label=label):
                self.assert_refused(entries)

    def test_negative_malformed_entry_units(self):
        for label, unit in {"empty": "", "int": 7, "bool": True,
                            "null": None, "space": "p1 0",
                            "slash": "p1/0", "blank": " "}.items():
            with self.subTest(label=label):
                self.assert_refused(build("p1-0", entry_ident=bid(unit)))

    def test_negative_inexact_entry_identity(self):
        cases = {
            "ord": bid("p1-0", ord=0),
            "parent": bid("p1-0", parent="x"),
            "entity": bid("p1-0", entity="constructor"),
            "module": bid("p1-0", module="Main"),
            "name": bid("p1-0", name="other"),
            "ns": bid("p1-0", ns="t"),
            "ord-only-binding": None,
        }
        for label, ident in cases.items():
            with self.subTest(label=label):
                if ident is None:
                    self.assert_refused(build("p1-0", root_binding={
                        "id": bid("p1-0", ord=0), "kind": "function", "refs": []}))
                else:
                    self.assert_refused(build("p1-0", entry_ident=ident))

    def test_negative_declaring_module_mismatch(self):
        cases = {
            "no-manifest": build("p1-0", declaring="Absent"),
            "other-manifest": build(
                "p1-0", declaring="Help",
                extra_docs=[manifest("Help2", "p1-0", [])]),
        }
        for label, entries in cases.items():
            with self.subTest(label=label):
                self.assert_refused(entries)

    def test_negative_duplicate_identities(self):
        root = {"id": bid("p1-0"), "kind": "function", "refs": []}
        dup_binding = build("p1-0", main_bindings=[root, copy.deepcopy(root)])
        dup_manifest = build("p1-0", extra_docs=[
            manifest(":Main", "p1-0", [{"id": bid("p1-0", name="x"),
                                        "kind": "function", "refs": []}])])
        for label, entries in {"binding": dup_binding,
                               "manifest": dup_manifest}.items():
            with self.subTest(label=label):
                self.assert_refused(entries)

    # Exact grammar contract: malformed units refuse even when the entry,
    # declaring manifest and root binding all name that same unit.
    def test_regression_triply_matching_malformed_units_refused(self):
        for unit in ["p1:0", "p1@0", "-p1", ".p1", "+p1", "p1 0", "p1/0",
                     "p1\\0", "!p1", "p1!", "é", "p1é", "main:0", ""]:
            with self.subTest(unit=unit):
                self.assert_refused(build(unit))

    def test_positive_unit_grammar_boundaries(self):
        for unit in ["A", "_", "9", "a+b.c-d_e", "Z9_+.x-y", "main0"]:
            with self.subTest(unit=unit):
                self.assert_pruned(build(unit), {"main", "help"})

    def test_positive_legacy_main_manifest_unit_missing_only(self):
        cases = {
            "omitted": build("main", manifest_unit=MISSING),
            "exact": build("main", manifest_unit="main"),
        }
        for label, entries in cases.items():
            with self.subTest(label=label):
                self.assert_pruned(entries, {"main", "help"})

    def test_negative_explicit_main_manifest_unit_mismatch_refused(self):
        cases = {
            "placeholder-u": build("main", manifest_unit="u"),
            "other-valid": build("main", manifest_unit="other"),
            "null": build("main", manifest_unit=None),
        }
        for label, entries in cases.items():
            with self.subTest(label=label):
                self.assert_refused(entries)

    def test_negative_missing_manifest_unit_named_refused(self):
        for unit in ["p1-0", "ghc-internal-0.1"]:
            with self.subTest(unit=unit):
                self.assert_refused(build(unit, manifest_unit=MISSING))

    def test_negative_malformed_manifest_unit_with_main_refused(self):
        for unit in ["p1:0", "", "p1 0", "-p1", 7]:
            with self.subTest(unit=repr(unit)):
                self.assert_refused(build("main", manifest_unit=unit))


if __name__ == "__main__":
    unittest.main()
