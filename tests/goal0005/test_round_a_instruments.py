# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 review round A (pin e4b3ed1d), findings 2, 3, 4 and 5: the
classifier's and the audit's repairs, on synthetic JSTG v2 documents.

* Sized shifts (finding 2): a literal count at or above the width is reported
  (`uncheckedShiftLInt8#` by 40); a count masked by `andI#` with width - 1 is
  accepted, and one masked by a wider mask is reported. The word-size shift by
  64 stays reported.
* P04 (finding 3, revised on the operator's decision): one case expression
  needs a default and a literal alternative, or a default and at least two
  alternatives of an ordinary data type. A literal case with a default is P04,
  and so is an algebraic case with a default and two constructors. The same
  cases without their literal, or with one constructor, are not. Neither is a
  primop case's default beside two single-alternative unboxed-tuple matches
  (round A's probe).
* Floating results (finding 4, freeze §7.1): a Double# reaching an integer
  through `decodeDouble_2Int#` is reported; through `castDoubleToWord64#` or
  `<##` it is not, and neither is a Double# result.
* Audit (finding 5): an external constructor worker of arity 1 passed as a
  value is reported; a program function passed as a value stays reported.

Builds nothing. Not covered: the corpus itself, whose verdicts before and after
these repairs are recorded under oracle/0005/evidence/; documents GHC would not
produce, beyond the shapes built here.

Run through `make goal0005-tests`.
"""
from __future__ import annotations

import importlib.util
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, ROOT / "scripts" / f"{name}.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


classify = _load("goal0005_classify")
audit = _load("goal0005_audit")
REF = {lv: ["f"] for lv in classify.LEVELS}


def top(name: str) -> dict:
    return {"entity": "binding", "module": "M", "name": name, "ns": "v", "unit": "main"}


def loc(name: str, ord_: int) -> dict:
    return {"entity": "binding", "name": name, "ns": "v", "ord": ord_}


def ref(ident: dict) -> dict:
    return {"e": "app", "fun": ident, "args": []}


def var(ident: dict) -> dict:
    return {"var": ident}


def number(value: str) -> dict:
    return {"l": "number", "type": "int", "value": value}


def op(name: str, args: list, reps: list) -> dict:
    return {"e": "op", "op": {"k": "primop", "name": name}, "args": args, "result_reps": reps}


def closure(args: list, body: dict) -> dict:
    return {"kind": "closure", "update": "reentrant", "ccs": "none", "free": [], "args": args, "body": body}


def document(level: str, binds: list, constructors=(), externals=()) -> dict:
    return {"opt": level, "opt_flags": ["f"], "module": {"name": "M", "unit": "main"},
            "bindings": [{"kind": "bind", "rec": False, "binds": binds}],
            "constructors": list(constructors), "externals": list(externals)}


def entry(arg: dict, body: dict) -> dict:
    return {"binder": {"id": top("entry"), "reps": ["lifted"]}, "rhs": closure([arg], body)}


def verdict(binds: list, constructors=()) -> dict:
    return classify.classify("M.entry", {lv: [document(lv, binds, constructors)] for lv in classify.LEVELS}, REF)


N = loc("n", 0)
N_ARG = {"id": N, "reps": ["int"]}


def errors(binds: list, level: str = "-O0") -> list[str]:
    return verdict(binds)["levels"][level]["wellformed_errors"]


class SizedShifts(unittest.TestCase):
    def shift(self, name: str, count: dict, reps: list) -> list[str]:
        return errors([entry(N_ARG, op(name, [var(N), count], reps))])

    def masked(self, mask: str) -> list[str]:
        m = loc("m", 1)
        body = {"e": "case", "scrut": op("andI#", [var(N), {"lit": number(mask)}], ["int"]),
                "binder": {"id": m, "reps": ["int"]}, "alt_type": {"rep": "int", "t": "prim"},
                "alts": [{"con": {"c": "default"}, "binders": [],
                          "rhs": op("uncheckedShiftLInt8#", [var(N), var(m)], ["int8"])}]}
        return errors([entry(N_ARG, body)])

    def test_a_literal_count_past_the_width_is_reported(self) -> None:
        self.assertEqual(self.shift("uncheckedShiftLInt8#", {"lit": number("40")}, ["int8"]),
                         ["uncheckedShiftLInt8#: literal shift count out of range"])

    def test_a_count_masked_to_the_width_is_accepted_and_a_wider_mask_is_not(self) -> None:
        self.assertEqual(self.masked("7"), [])
        self.assertEqual(self.masked("15"), ["uncheckedShiftLInt8#: shift count is neither a literal nor masked"])

    def test_the_word_size_shift_stays_reported(self) -> None:
        """Control."""
        self.assertEqual(self.shift("uncheckedIShiftL#", {"lit": number("64")}, ["int"]),
                         ["uncheckedIShiftL#: literal shift count out of range"])


TYCON = {"entity": "tycon", "module": "M", "name": "C", "unit": "main"}
RED = {"entity": "constructor", "module": "M", "name": "Red", "ns": "d", "unit": "main"}
GREEN = {"entity": "constructor", "module": "M", "name": "Green", "ns": "d", "unit": "main"}
COLOURS = [{"id": RED, "rep_arity": 0, "tag": 1, "tycon": TYCON, "field_reps": []},
           {"id": GREEN, "rep_arity": 0, "tag": 2, "tycon": TYCON, "field_reps": []}]
TUP = {"entity": "constructor", "module": "GHC.Prim", "name": "(#,#)", "ns": "d", "unit": "ghc-prim"}


class P04Cases(unittest.TestCase):
    def categories(self, binds: list, constructors=()) -> list[str]:
        return verdict(binds, constructors)["categories_at_both_levels"]

    def literal_case(self, with_literal: bool) -> dict:
        alts = [{"con": {"c": "default"}, "binders": [], "rhs": {"e": "lit", "lit": number("2")}}]
        if with_literal:
            alts.append({"con": {"c": "lit", "lit": number("1")}, "binders": [], "rhs": ref(N)})
        return {"e": "case", "scrut": ref(N), "binder": {"id": loc("s", 1), "reps": ["int"]},
                "alt_type": {"rep": "int", "t": "prim"}, "alts": alts}

    def colour_case(self, constructors: list) -> dict:
        c = loc("c", 2)
        alts = [{"con": {"c": "default"}, "binders": [], "rhs": {"e": "lit", "lit": number("0")}}]
        alts += [{"con": {"c": "data", "con": k}, "binders": [], "rhs": {"e": "lit", "lit": number(str(i + 1))}}
                 for i, k in enumerate(constructors)]
        return {"e": "case", "scrut": ref(c), "binder": {"id": loc("s", 3), "reps": ["lifted"]},
                "alt_type": {"t": "alg", "tycon": TYCON}, "alts": alts}

    def test_a_literal_case_with_a_default_is_p04(self) -> None:
        self.assertIn("P04", self.categories([entry(N_ARG, self.literal_case(True))]))

    def test_a_default_without_a_literal_is_not_p04(self) -> None:
        self.assertNotIn("P04", self.categories([entry(N_ARG, self.literal_case(False))]))

    def test_an_algebraic_case_with_a_default_and_two_constructors_is_p04(self) -> None:
        arg = {"id": loc("c", 2), "reps": ["lifted"]}
        self.assertIn("P04", self.categories([entry(arg, self.colour_case([RED, GREEN]))], COLOURS))
        self.assertNotIn("P04", self.categories([entry(arg, self.colour_case([RED]))], COLOURS))

    def test_tuple_matches_beside_a_primop_default_are_not_p04(self) -> None:
        """Round A's probe: before the revision this counted as P04."""
        r, a, b, c, d = loc("r", 1), loc("a", 2), loc("b", 3), loc("c", 4), loc("d", 5)
        tup_desc = {"id": TUP, "rep_arity": 2, "tag": 1, "tycon": {"entity": "tycon"}, "unboxed": "tuple"}

        def multi(scrut: dict, x: dict, y: dict, rhs: dict, ord_: int) -> dict:
            return {"e": "case", "scrut": scrut, "binder": {"id": loc("t", ord_), "reps": []},
                    "alt_type": {"arity": 2, "t": "multi"},
                    "alts": [{"con": {"c": "data", "con": TUP}, "rhs": rhs,
                              "binders": [{"id": x, "reps": ["int"]}, {"id": y, "reps": ["int"]}]}]}

        body = {"e": "case", "scrut": op("+#", [var(N), {"lit": number("1")}], ["int"]),
                "binder": {"id": r, "reps": ["int"]}, "alt_type": {"rep": "int", "t": "prim"},
                "alts": [{"con": {"c": "default"}, "binders": [],
                          "rhs": multi({"e": "app", "fun": top("split"), "args": [var(r)]}, a, b,
                                       multi({"e": "app", "fun": top("split"), "args": [var(a)]}, c, d,
                                             op("+#", [var(b), var(d)], ["int"]), 7), 6)}]}
        split = {"binder": {"id": top("split"), "reps": ["lifted"]},
                 "rhs": closure([N_ARG], {"e": "con", "con": TUP, "args": [var(N), var(N)], "arg_reps": []})}
        cats = self.categories([split, entry(N_ARG, body)], [tup_desc])
        self.assertNotIn("P04", cats)
        self.assertIn("P11", cats)


class FloatingResults(unittest.TestCase):
    def errors_for(self, name: str, reps: list) -> list[str]:
        x = loc("x", 1)
        return errors([entry({"id": x, "reps": ["double"]}, op(name, [var(x)], reps))])

    def test_decode_to_integers_is_reported(self) -> None:
        self.assertEqual(self.errors_for("decodeDouble_2Int#", ["int", "word", "word", "int"]),
                         ["decodeDouble_2Int#: a floating value reaches an integer other than through "
                          "castDoubleToWord64#, castFloatToWord32# or a comparison"])

    def test_casts_comparisons_and_floating_results_are_accepted(self) -> None:
        """Control."""
        self.assertEqual(self.errors_for("castDoubleToWord64#", ["word64"]), [])
        self.assertEqual(self.errors_for("<##", ["int"]), [])
        self.assertEqual(self.errors_for("negateDouble#", ["double"]), [])


class AuditConstructorValues(unittest.TestCase):
    JUST = {"entity": "binding", "module": "GHC.Internal.Maybe", "name": "Just", "ns": "d", "unit": "ghc-internal"}

    def violations(self, value: dict, externals=()) -> list[str]:
        g = loc("g", 8)
        apply = {"binder": {"id": top("apply"), "reps": ["lifted"]},
                 "rhs": closure([{"id": g, "reps": ["lifted"]}, N_ARG], {"e": "lit", "lit": number("0")})}
        use = entry(N_ARG, {"e": "app", "fun": top("apply"), "args": [var(value), var(N)]})
        docs = {lv: [document(lv, [apply, use], externals=externals)] for lv in classify.LEVELS}
        manifests = {lv: [{"bindings": [{"id": top("entry"), "kind": "function"}, {"id": top("apply"), "kind": "function"}]}]
                     for lv in classify.LEVELS}
        return audit.audit("M.entry", docs, manifests)

    def test_a_constructor_worker_used_as_a_value_is_reported(self) -> None:
        ext = {"id": self.JUST, "arity": 1, "lf": "constructor", "details": "con-worker", "reps": ["lifted"]}
        self.assertEqual(self.violations(self.JUST, [ext]), [
            f"{lv} entry: constructor Just with arity above 0 used as a value (binding not recorded as refused)"
            for lv in classify.LEVELS])

    def test_a_function_used_as_a_value_stays_reported(self) -> None:
        """Control."""
        self.assertEqual(self.violations(top("apply")), [
            f"{lv} entry: function apply used as a value (binding not recorded as refused)" for lv in classify.LEVELS])


if __name__ == "__main__":
    unittest.main()
