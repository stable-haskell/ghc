# SPDX-License-Identifier: Apache-2.0
"""Compiler closure slices with repeated occurrence names.

The field/function and ordinal cases reproduce the binder identities
emitted by GHC.Types.Name.Occurrence and GHC.Utils.Binary.
"""
import importlib.util
import unittest
from pathlib import Path

_root = Path(__file__).resolve().parent.parent
_spec = importlib.util.spec_from_file_location(
    "build_testsuite_closure", _root / "scripts" / "build_testsuite_closure.py")
btc = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(btc)

_UNIT = "ghc-9.14"


def _ident(module, name, ns="v", unit=_UNIT, parent=None, ord=None,
           entity="binding"):
    ident = {"entity": entity, "module": module, "name": name,
             "ns": ns, "unit": unit}
    if parent is not None:
        ident["parent"] = parent
    if ord is not None:
        ident["ord"] = ord
    return ident


def _bind(module, name, refs=(), **kw):
    return {"binder": {"id": _ident(module, name, **kw)},
            "rhs": {"args": list(refs)}}


def _doc(module, binds, externals=()):
    return {"module": {"name": module, "unit": _UNIT},
            "bindings": [{"kind": "bind", "binds": list(binds)}],
            "externals": [{"id": e} for e in externals]}


def _kept_keys(doc):
    keys = set()
    for group in doc["bindings"]:
        binds = group["binds"] if group["kind"] == "bind" else [group]
        for bind in binds:
            ident = bind["binder"]["id"]
            keys.add((ident.get("name"), ident.get("ns"),
                      ident.get("parent"), ident.get("ord")))
    return keys


class SliceIdentityRegressionTest(unittest.TestCase):
    def test_occnamefs_field_and_function_not_aliased(self):
        # Regression: pre-fix this refused (duplicate printed name
        # occNameFS). The precise ns=f/parent=OccName field is
        # reached; the ns=v function of the same name is pruned.
        mod = "GHC.Types.Name.Occurrence"
        doc = _doc(mod, [
            _bind(mod, "lookupOccEnv",
                  [_ident(mod, "occNameFS", ns="f", parent="OccName")]),
            _bind(mod, "occNameFS", ns="f", parent="OccName"),
            _bind(mod, "occNameFS"),
        ])
        sliced = btc._slice_reachable_bindings(
            doc, frozenset({"lookupOccEnv"}))
        self.assertIsNotNone(sliced)
        self.assertEqual(_kept_keys(sliced), {
            ("lookupOccEnv", "v", None, None),
            ("occNameFS", "f", "OccName", None)})

    def test_lp_ordinals_not_aliased(self):
        # Regression: pre-fix this refused (duplicate printed names
        # $lp/$l$wloop). Only the ord=1 $lp the seed references
        # survives; ord 0/2 and $l$wloop are pruned.
        mod = "GHC.Utils.Binary"
        doc = _doc(mod, [
            _bind(mod, "readBinMem", [_ident(mod, "$lp", ord=1)]),
            _bind(mod, "$lp", ord=0), _bind(mod, "$lp", ord=1),
            _bind(mod, "$lp", ord=2),
            _bind(mod, "$l$wloop", ord=0), _bind(mod, "$l$wloop", ord=1),
        ])
        sliced = btc._slice_reachable_bindings(
            doc, frozenset({"readBinMem"}))
        self.assertIsNotNone(sliced)
        self.assertEqual(_kept_keys(sliced), {
            ("readBinMem", "v", None, None), ("$lp", "v", None, 1)})


class SliceIdentityPositiveTest(unittest.TestCase):
    def test_externals_pruned_by_full_identity(self):
        # Positive (+): foreign ns/parent/ord each select only the
        # matching external row; same-name siblings are dropped.
        mod = "GHC.Utils.Binary"
        row_f = _ident("Other.Mod", "foo", ns="f", parent="Rec")
        row_v = _ident("Other.Mod", "foo")
        row_o0 = _ident("Other.Mod", "bar", ord=0)
        row_o1 = _ident("Other.Mod", "bar", ord=1)
        doc = _doc(mod, [
            _bind(mod, "readBinMem", [
                _ident("Other.Mod", "foo", ns="f", parent="Rec"),
                _ident("Other.Mod", "bar", ord=1)]),
        ], externals=[row_f, row_v, row_o0, row_o1])
        sliced = btc._slice_reachable_bindings(
            doc, frozenset({"readBinMem"}))
        self.assertIsNotNone(sliced)
        self.assertEqual([e["id"] for e in sliced["externals"]],
                         [row_f, row_o1])

    def test_legacy_name_only_idents_still_slice(self):
        # Compatibility (+): (entity, module, name)-only documents
        # resolve exactly as before the full-ident change.
        mod = "GHC.Types.Name.Occurrence"

        def ref(name):
            return {"entity": "binding", "module": mod, "name": name}

        doc = {"module": {"name": mod},
               "bindings": [{"kind": "bind", "binds": [
                   {"binder": {"id": ref("lookupOccEnv")},
                    "rhs": {"args": [ref("$wlookupOccEnv")]}},
                   {"binder": {"id": ref("$wlookupOccEnv")},
                    "rhs": {"args": []}},
                   {"binder": {"id": ref("writeOnly")},
                    "rhs": {"args": []}}]}],
               "externals": []}
        sliced = btc._slice_reachable_bindings(
            doc, frozenset({"lookupOccEnv"}))
        self.assertIsNotNone(sliced)
        self.assertEqual({k[0] for k in _kept_keys(sliced)},
                         {"lookupOccEnv", "$wlookupOccEnv"})


class SliceIdentityNegativeTest(unittest.TestCase):
    def test_true_duplicate_full_identity_refuses(self):
        # Negative (-): two binds with the identical full identity
        # still refuse, for both the ns and the ord axes.
        mod = "GHC.Types.Name.Occurrence"
        doc = _doc(mod, [
            _bind(mod, "lookupOccEnv"),
            _bind(mod, "occNameFS", ns="f", parent="OccName"),
            _bind(mod, "occNameFS", ns="f", parent="OccName")])
        self.assertIsNone(btc._slice_reachable_bindings(
            doc, frozenset({"lookupOccEnv"})))
        bmod = "GHC.Utils.Binary"
        doc = _doc(bmod, [
            _bind(bmod, "readBinMem"),
            _bind(bmod, "$lp", ord=1), _bind(bmod, "$lp", ord=1)])
        self.assertIsNone(btc._slice_reachable_bindings(
            doc, frozenset({"readBinMem"})))

    def test_ambiguous_seed_name_refuses(self):
        # Negative (-): a seed printed name defined at more than
        # one full identity is ambiguous and refuses (ns and ord).
        mod = "GHC.Types.Name.Occurrence"
        doc = _doc(mod, [
            _bind(mod, "occNameFS", ns="f", parent="OccName"),
            _bind(mod, "occNameFS")])
        self.assertIsNone(btc._slice_reachable_bindings(
            doc, frozenset({"occNameFS"})))
        bmod = "GHC.Utils.Binary"
        doc = _doc(bmod, [_bind(bmod, "$lp", ord=0),
                          _bind(bmod, "$lp", ord=1)])
        self.assertIsNone(btc._slice_reachable_bindings(
            doc, frozenset({"$lp"})))

    def test_ambiguous_ref_refuses(self):
        # Negative (-): a kept bind referencing $lp without ord,
        # where ord 0 and ord 1 both exist, cannot resolve to
        # exactly one node and refuses rather than aliasing both.
        mod = "GHC.Utils.Binary"
        doc = _doc(mod, [
            _bind(mod, "readBinMem", [_ident(mod, "$lp")]),
            _bind(mod, "$lp", ord=0), _bind(mod, "$lp", ord=1)])
        self.assertIsNone(btc._slice_reachable_bindings(
            doc, frozenset({"readBinMem"})))

    def test_malformed_idents_refuse(self):
        # Negative (-): non-int ord / non-str ns fail closed, in a
        # binder, in a kept RHS reference, and in an external row.
        mod = "GHC.Utils.Binary"
        bad_binder = _doc(mod, [
            _bind(mod, "readBinMem"),
            _bind(mod, "$lp", ord="1")])
        bad_ns = _doc(mod, [
            _bind(mod, "readBinMem"),
            _bind(mod, "$lp", ns=3, ord=1)])
        bad_ref = _doc(mod, [
            _bind(mod, "readBinMem",
                  [_ident(mod, "$lp", ord="1")]),
            _bind(mod, "$lp", ord=1)])
        bad_external = _doc(mod, [_bind(mod, "readBinMem")],
                            externals=[_ident("Other.Mod", "bar",
                                              ord="x")])
        for label, doc in (("binder-ord", bad_binder),
                           ("binder-ns", bad_ns),
                           ("ref-ord", bad_ref),
                           ("external-ord", bad_external)):
            with self.subTest(shape=label):
                self.assertIsNone(btc._slice_reachable_bindings(
                    doc, frozenset({"readBinMem"})))


    def test_invalid_reference_in_retained_rhs_refuses(self):
        mod = "GHC.Types.Name.Occurrence"
        for bad in ({"entity": "binding", "name": 3},
                    {"entity": None, "name": "occNameFS"},
                    {"entity": "binding", "name": "occNameFS", "ord": True}):
            with self.subTest(ref=bad):
                self.assertIsNone(btc._slice_reachable_bindings(
                    _doc(mod, [_bind(mod, "root", [bad])]), frozenset({"root"})))

    def test_same_module_name_in_another_unit_is_external(self):
        mod = "GHC.Utils.Binary"
        foreign = _ident(mod, "$lp", unit="other-unit")
        doc = _doc(mod, [_bind(mod, "root", [foreign]), _bind(mod, "$lp")],
                   [_ident(mod, "$lp"), foreign])
        sliced = btc._slice_reachable_bindings(doc, frozenset({"root"}))
        self.assertIsNotNone(sliced)
        self.assertEqual(_kept_keys(sliced), {("root", "v", None, None)})
        self.assertEqual(sliced["externals"], [{"id": foreign}])



class ConstructorWorkerTest(unittest.TestCase):
    def slice(self, name, owner, externals):
        mod = "GHC.Cmm.Dataflow.Label"
        ref = _ident(owner, name, ns="d", entity="constructor")
        doc = _doc(mod, [_bind(mod, "root", [ref])], externals)
        return btc._slice_reachable_bindings(doc, frozenset({"root"}))["externals"]

    def test_word64_set_nil_worker(self):
        # The data constructor and its imported worker occupy different
        # namespaces in the producer's GHC.Cmm.Dataflow.Label document.
        owner = "GHC.Data.Word64Set.Internal"
        worker = _ident(owner, "Nil")
        self.assertEqual(self.slice("Nil", owner, [worker]), [{"id": worker}])

    def test_retain_both_constructor_and_worker_in_source_order(self):
        for name in ("False", "True", "[]"):
            owner = "GHC.Internal.Types"
            matches = [_ident(owner, name),
                       _ident(owner, name, ns="d", entity="constructor")]
            self.assertEqual(self.slice(name, owner, matches),
                             [{"id": row} for row in matches])

    def test_constructor_does_not_keep_a_foreign_homonym(self):
        owner = "GHC.Data.Word64Set.Internal"
        rows = [_ident(owner, "Nil", unit="unrelated"),
                _ident("AnotherModule", "Nil"),
                _ident(owner, "Nil", ns="f", parent="Record")]
        self.assertEqual(self.slice("Nil", owner, rows), [])


if __name__ == "__main__":
    unittest.main()
