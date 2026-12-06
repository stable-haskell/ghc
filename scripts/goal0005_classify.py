#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 classifier: categories, feature vectors and well-formed input.

docs/testing/GOAL-0005-FREEZE.md §7.1, §7.5 and §7.6. It reads only JSTG v2
documents (docs/spec/JSTG-V2.md), one set per optimisation level, and never
runs a compiler.

  goal0005_classify.py --entry Module.entry --reference REF.json
      --level -O0 DOC.jstg.json... --level -O1 DOC.jstg.json...

prints one canonical JSON verdict: for each level the feature vector, the
§7.2 categories whose predicates hold, the local known functions, and every
well-formedness error; and the categories that hold at both levels.
`REF.json` maps each level to the `opt_flags` of a pragma-free reference
module built at that level.

Exit status: 0 the documents classify (a verdict is printed, even with
errors in it); 2 usage; 3 a document is refused (wrong `opt`, `opt_flags`
that differ from the reference, a missing entry).

Uncovered dimensions (freeze §2): the classifier reads documents, not
sources, so a pragma is found by `scan_pragmas` over the sources, and an
unboxed sum that unarises into a tuple is not recognised as a sum: that two P11
programs return an unboxed sum in source is settled by reading their sources.
Reachability follows `app` functions, `var` arguments and constructor
right-hand-side arguments; it does not model evaluation order.

`within_category` offers the primop set as a fallback in **every** category,
while freeze §7.5 grants it only "where a predicate names primops" -- P01 and
P02, the two whose `NAMED_COMPONENTS` is `("primops",)`. Measured over the
committed corpus at both levels: 118 pair-levels are separated by that fallback
alone, in categories §7.5 does not cover (P04 30, P05 20, P06 2, P09 4, P10 14,
P11 18, P12 30). No pair is `"same"`, so no pair fails §7.5's distinctness
outright; the bound is that the *reason* they differ is broader than §7.5
states.

Which of those can be narrowed is a question about each category's floor -- the
fewest colliding pairs its programs can be spread over the values its named
component can take -- and not, as an earlier wording of this paragraph had it,
about whether the component's `0` is forbidden. That only shows the floor exceeds
zero.

Two floors answer two different questions, and this table marks which each row
gives. An **observed** floor spreads the programs over the values the committed
corpus exhibits: it is what re-balancing the corpus alone could reach. A
**constructed** floor spreads them over values a probe built and measured outside
the corpus, so reaching it means writing new programs. Measured per program; no
named component differs between the two levels except `P01WordArith`'s primop
set, which does not move P01's floor:

The `split` column is how many programs sit on each observed value; the floor is
that many programs spread as evenly as those values allow.

  P05   5 programs, 1 value,  split [5]      now 20, floor 20 obs                 at floor, forced
  P12   6 programs, 1 value,  split [6]      now 30, floor 30 obs                 at floor, forced
  P06   3 programs, 2 values, split [2,1]    now  2, floor  2 obs                 at floor
  P09   4 programs, 2 values, split [2,2]    now  4, floor  4 obs                 at floor
  P11   7 programs, 2 values, split [4,3]    now 18, floor 18 obs,  6 constructed at floor
  P10   6 programs, 2 values, split [4,2]    now 14, floor 12 obs                 TWO ABOVE
  P04   7 programs, 2 values, split [6,1]    now 30, floor 18 obs, 10 constructed TWELVE ABOVE

P05 and P12 each reach one value here, but on evidence of different strength,
and round G's finding 4 is that an earlier wording gave both as proofs.

P12 **is** a proof from the predicate: a program in this category spans two or
more modules, `bucket` returns `many` for any count above one, so `modules` can
take no other value and every same-category pair collides however the corpus is
written.

P05 is a **measurement, not a proof**. `categories` admits a program only when it
both builds and matches a same-module constructor, so the count cannot be `0`;
that alone leaves `1` open. Four shapes were built to reach `1` and all four
failed, on two mechanisms -- a single-constructor type is unboxed away at -O1, so
the program leaves P05 altogether, and a sum type has every constructor named by
the expanded match, carrying the count past one. Both are facts about GHC's
worker/wrapper and match expansion, not about the predicate, so the honest claim
is that `1` was not reached by four attempts, not that it is unreachable.

Which categories sit at their observed floor is the table's verdict column. Six
rounds of corrections landed in a prose restatement of it, and three successive
versions of the guarding test were each evaded through one (H-1, I-1, J-1), so
the per-category claim belongs in the column. The column is checked -- and round
L found that "checked" had been overstated twice over. The cell accepted any
trailing text, so `at floor, forced; P04 sits at its observed floor` passed with
every test green, putting the evaded claim *inside* the checked column (L-1);
that cell is now anchored. And the two sentences below **do** state P10's and
P04's floor positions, in prose, contrary to what this paragraph said until now
(K-3, L-3): they are checked by the word-gap parser, not by the table.

P10 is two pair-levels above its observed floor, on a `[4,2]` split against a
balanced `[3,3]`. **P04 is twelve above**, on a `[6,1]` split against a balanced
`[4,3]`; moving two programs to the minority value would take it from 30 to 18.
`ff45d107` records the operator declining P10's narrowing on cost, and P04's was
declined the same way, rather than either being impossible.

P04's and P11's **constructed** floors of 10 and 6 are a further step again: they
need programs written at `alt_types` values this corpus does not contain, which
probe6 built and measured. Do not read them as what re-balancing could reach.

This paragraph was corrected in six consecutive rounds, and three successive
versions of the test guarding it were each evaded by the next round. D-3 raised
the bound; E-3 falsified its P10 claim; F-3 separated observed floors from
constructed ones; G-1 caught a sentence asserting P04 sat at a floor its own
table put twelve pair-levels below; H-1 found the first test reading only the
table while two corrections had landed in the headline and the prose; I-1 found
the second reading only a prefix of each sentence; J-1 found the third reading a
"sentence" that an abbreviation could truncate.

Each repair parsed more prose. This one parses less.
`tests/goal0005/test_declared_floors.py` now checks the **table's rows**, with the
magnitude word in each ABOVE verdict and no category named twice; the **headline**
total and its per-category list, each required to occur exactly once; every **gap
stated in words**; and one invariant that replaces the sentence parsers
altogether -- every category id anywhere in this docstring must be one the table
states, or one of the two the freeze grants the fallback outright. Prose no
parser reads therefore cannot introduce a category at all.

What remains unchecked is the prose itself. It does still state two categories'
floor positions -- P10's and P04's, four paragraphs above -- and those two are
read by the word-gap parser; any *other* floor sentence would go unread, which is
the declared gap K-3 named and this sentence wrongly denied until round L.
The P12 proof, the P05 measurement, the constructed-floor caveat
and this history are hand-written; each restates a figure the table or headline
pins, so a reader can re-derive it, but no gate will. Nor is the third copy of
these figures, in `oracle/0005/AC-STATUS.md`'s rows, read by any instrument.

One control over the gap comparison was lost when that test was rewritten
wholesale and was restored after round J found the loss by mutation testing.

See `oracle/0005/AC-STATUS.md`, round D finding 3, round E finding 3, round F
finding 3, round G finding 1, round H finding 1, round I finding 1 and round J
findings 1 to 4, which corrected this paragraph and then the instrument guarding
it three times over.
"""
from __future__ import annotations

import json
import re
import sys
from pathlib import Path

LEVELS = ("-O0", "-O1")

# --- §7.1 well-formed input ------------------------------------------------

INT_DIVISION = {"quotInt#", "remInt#", "quotRemInt#", "quotWord#", "remWord#", "quotRemWord#",
                "quotInt8#", "remInt8#", "quotInt16#", "remInt16#", "quotInt32#", "remInt32#",
                "quotInt64#", "remInt64#", "quotWord8#", "remWord8#", "quotWord16#", "remWord16#",
                "quotWord32#", "remWord32#", "quotWord64#", "remWord64#"}
SHIFTS = {"uncheckedIShiftL#": 64, "uncheckedIShiftRA#": 64, "uncheckedIShiftRL#": 64,
          "uncheckedShiftL#": 64, "uncheckedShiftRL#": 64,
          "uncheckedIShiftL64#": 64, "uncheckedIShiftRA64#": 64, "uncheckedIShiftRL64#": 64,
          "uncheckedShiftL64#": 64, "uncheckedShiftRL64#": 64}
for _bits in (8, 16, 32):
    for _shift in ("L", "RA", "RL"):
        SHIFTS[f"uncheckedShift{_shift}Int{_bits}#"] = _bits
    for _shift in ("L", "RL"):
        SHIFTS[f"uncheckedShift{_shift}Word{_bits}#"] = _bits
LITERAL_ONLY_FP = {"/##", "divideFloat#", "sqrtDouble#", "sqrtFloat#",
                   "double2Int#", "double2Word#", "float2Int#", "float2Word#",
                   "decodeDouble_Int64#", "decodeFloat_Int#"}
BOUNDED_FP = {"+##", "-##", "*##", "plusFloat#", "minusFloat#", "timesFloat#"}
INT_TO_FP = {"int2Double#", "word2Double#", "int2Float#", "word2Float#"}
FP_REPS = {"double", "float"}
FP_TO_INTEGER = {"castDoubleToWord64#", "castFloatToWord32#",
                 "==##", "/=##", "<##", "<=##", ">##", ">=##",
                 "eqFloat#", "neFloat#", "ltFloat#", "leFloat#", "gtFloat#", "geFloat#"}


def floating_family(name: str) -> bool:
    """A primop whose name marks a Double# or Float# operation."""
    return name.endswith("##") or "Double" in name or "Float" in name

# --- §7.2 category vocabulary ----------------------------------------------

P01_PRIMOPS = {"+#", "-#", "*#", "==#", "/=#", "<#", "<=#", ">#", ">=#", "negateInt#",
               "plusWord#", "minusWord#", "timesWord#", "eqWord#", "neWord#", "ltWord#", "leWord#",
               "gtWord#", "geWord#", "and#", "or#", "xor#", "not#", "andI#", "orI#", "xorI#", "notI#",
               "eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#", "ord#", "chr#",
               "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#",
               "uncheckedShiftL#", "uncheckedShiftRL#", "int2Word#", "word2Int#",
               "quotInt#", "remInt#", "quotWord#", "remWord#"}
P02_PRIMOPS = {"+##", "-##", "*##", "/##", "sqrtDouble#", "negateDouble#", "fabsDouble#",
               "==##", "/=##", "<##", "<=##", ">##", ">=##",
               "plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#", "sqrtFloat#", "negateFloat#",
               "fabsFloat#", "eqFloat#", "neFloat#", "ltFloat#", "leFloat#", "gtFloat#", "geFloat#",
               "int2Double#", "word2Double#", "int2Float#", "word2Float#",
               "castDoubleToWord64#", "castFloatToWord32#", "castWord64ToDouble#", "castWord32ToFloat#"}
NARROW_REPS = {"int8", "int16", "int32", "int64", "word8", "word16", "word32", "word64"}


def literal_bounded(lit: dict) -> bool:
    """A `double` or `float` literal of magnitude at most 2^53 (freeze §7.1).

    Read from the IEEE 754 bit pattern with integer arithmetic only: a binary
    serialiser such as `struct` is forbidden in this tree (JSTG-V1 R1.6,
    patches/ghc/jstg/test_single_model.py). Infinities and NaNs are not bounded.
    """
    if lit.get("l") == "double":
        bits, exp_bits, frac_bits, bias = int(lit["bits"], 16), 11, 52, 1023
    elif lit.get("l") == "float":
        bits, exp_bits, frac_bits, bias = int(lit["bits"], 16), 8, 23, 127
    else:
        return False
    exponent = (bits >> frac_bits) & ((1 << exp_bits) - 1)
    fraction = bits & ((1 << frac_bits) - 1)
    if exponent == (1 << exp_bits) - 1:
        return False                      # infinity or NaN
    if exponent == 0:
        return True                       # zero or subnormal
    power = exponent - bias               # magnitude in [2^power, 2^(power+1))
    return power < 53 or (power == 53 and fraction == 0)


def canonical(value) -> str:
    return json.dumps(value, sort_keys=True, separators=(",", ":"), ensure_ascii=False)


def bucket(n: int) -> str:
    return "0" if n == 0 else "1" if n == 1 else "many"


class Refused(Exception):
    pass


# --- documents -------------------------------------------------------------

class Program:
    """The documents of one level: top-level bindings by identity key."""

    def __init__(self, docs: list[dict], level: str, reference_flags: list[str]):
        self.docs = docs
        self.unit = None
        self.modules: dict[str, dict] = {}
        self.top: dict[str, tuple[str, dict]] = {}      # key -> (module, BIND or string item)
        self.constructors: dict[str, dict] = {}
        self.externals: dict[str, dict] = {}
        # Note [B3 entry index]
        # `entry` used to re-parse every identity key (`json.loads` per key)
        # on each call. The index below is built in one pass over `top` on
        # first use and maps (module, name) to the first ord-less key, which
        # is exactly what the old linear scan returned. Documents are frozen
        # inputs within a run, so the lazily built index stays valid.
        self._entry_index: dict[tuple[str, str | None], str] = {}
        for d in docs:
            if d.get("opt") != level:
                raise Refused(f"{d['module']['name']}: opt is {d.get('opt')}, built at {level}")
            if d.get("opt_flags") != reference_flags:
                raise Refused(f"{d['module']['name']}: opt_flags differ from the reference at {level}")
            name = d["module"]["name"]
            self.unit = d["module"]["unit"]
            self.modules[name] = d
            for item in d["bindings"]:
                if item["kind"] == "bind":
                    for b in item["binds"]:
                        self.top[canonical(b["binder"]["id"])] = (name, {"bind": b, "rec": item["rec"]})
                else:
                    self.top[canonical(item["binder"]["id"])] = (name, {"string": item})
            for c in d["constructors"]:
                self.constructors[canonical(c["id"])] = c
            for e in d["externals"]:
                self.externals[canonical(e["id"])] = e

    def is_program(self, ident: dict) -> bool:
        return ident.get("unit") == self.unit and ident.get("module") in self.modules

    def entry(self, module: str, name: str) -> str:
        # See Note [B3 entry index]: one single-pass build, then O(1) lookups.
        index = self._entry_index
        if not index and self.top:
            for key, (mod, item) in self.top.items():
                ident = json.loads(key)
                if "ord" not in ident:
                    index.setdefault((mod, ident.get("name")), key)
        try:
            return index[(module, name)]
        except KeyError:
            raise Refused(f"no binding {module}.{name}") from None


# --- traversal ---------------------------------------------------------------

def arity(rhs: dict) -> int:
    return len(rhs["args"]) if rhs.get("kind") == "closure" else 0


class Walk:
    """Collects the facts of the bindings reachable from one entry."""

    def __init__(self, prog: Program):
        self.p = prog
        self.reachable: list[str] = []
        self.primops: set[str] = set()
        self.reps: set[str] = set()
        self.alt_types: set[str] = set()
        self.tail_calls = 0
        self.nontail_calls = 0
        self.self_tail = 0
        self.self_nontail = 0
        self.joins = 0
        self.rec_joins = 0
        self.multi_returns = 0
        self.p04_cases = 0   # case expressions with a default and a literal, or two ordinary data alternatives
        self.default_alts = 0
        self.lit_alts = 0
        self.data_alts = 0
        self.cons_built: dict[str, set[str]] = {"same": set(), "module": set(), "unit": set()}
        self.cons_matched: dict[str, set[str]] = {"same": set(), "module": set(), "unit": set()}
        self.lkf: set[str] = set()
        self.largest_local_group = 0
        self.modules_used: set[str] = set()
        self.wellformed: list[str] = []
        self.ops_with_args: list[tuple[str, list, dict, list]] = []   # (primop, args, local-def-map, result reps)
        # freeze §9: per top-level function, its self tail calls and the non-tail
        # known calls in its body; per recursive join point, the non-tail known
        # calls in its body. Not part of the feature vector.
        self.bodies: dict[str, dict[str, int]] = {}
        self.rec_join_bodies: dict[str, int] = {}

    # owner of a constructor relative to the binding's module
    def owner(self, con: dict, module: str) -> str:
        if con.get("module") == module and con.get("unit") == self.p.unit:
            return "same"
        if self.p.is_program(con):
            return "module"
        return "unit"

    def run(self, entry_key: str) -> None:
        work = [entry_key]
        seen = set()
        while work:
            key = work.pop()
            if key in seen:
                continue
            seen.add(key)
            self.reachable.append(key)
            module, item = self.p.top[key]
            self.modules_used.add(module)
            if "string" in item:
                self.reps.update(item["string"]["binder"]["reps"])
                continue
            bind = item["bind"]
            self.reps.update(bind["binder"]["reps"])
            rhs = bind["rhs"]
            refs: list[dict] = []
            if rhs["kind"] == "closure":
                for a in rhs["args"]:
                    self.reps.update(a["reps"])
                self.local_known_functions(rhs["body"])
                defs: dict[str, object] = {}
                tails, nontails = self.self_tail, self.self_nontail + self.nontail_calls
                self.expr(rhs["body"], True, key, module, refs, defs)
                self.bodies[key] = {"self_tail": self.self_tail - tails,
                                    "nontail": self.self_nontail + self.nontail_calls - nontails}
            else:
                self.cons_built[self.owner(rhs["con"], module)].add(canonical(rhs["con"]))
                for a in rhs["args"]:
                    if "var" in a:
                        refs.append(a["var"])
            # Note [B3 canonical once per ref]
            # The old form serialized each referenced identity twice on a
            # hit (`canonical(r)` in the membership test and again for the
            # append). One serialization per ref, same order and members.
            top = self.p.top
            is_program = self.p.is_program
            for r in refs:
                if not is_program(r):
                    continue
                key = canonical(r)
                if key in top:
                    work.append(key)

    def expr(self, e: dict, tail: bool, self_key: str, module: str, refs: list, defs: dict) -> None:
        kind = e["e"]
        if kind == "app":
            f = e["fun"]
            for a in e["args"]:
                self.arg(a, refs)
            # See Note [B3 canonical once per ref]: serialize at most once,
            # and only for program idents, as the old short-circuit did.
            if not self.p.is_program(f):
                return
            fkey = canonical(f)
            if fkey in self.p.top:
                refs.append(f)
                callee = self.p.top[fkey][1]
                if "bind" in callee and arity(callee["bind"]["rhs"]) == len(e["args"]) and e["args"]:
                    if canonical(f) == self_key:
                        if tail:
                            self.self_tail += 1
                        else:
                            self.self_nontail += 1
                    elif tail:
                        self.tail_calls += 1
                    else:
                        self.nontail_calls += 1
        elif kind == "lit":
            pass
        elif kind == "con":
            con = e["con"]
            # See Note [B3 canonical once per ref].
            ckey = canonical(con)
            desc = self.p.constructors.get(ckey, {})
            if desc.get("unboxed") == "tuple":
                if tail:
                    self.multi_returns += 1
            else:
                self.cons_built[self.owner(con, module)].add(ckey)
            for a in e["args"]:
                self.arg(a, refs)
        elif kind == "op":
            op = e["op"]
            if op["k"] == "primop":
                self.primops.add(op["name"])
                self.ops_with_args.append((op["name"], e["args"], dict(defs), e.get("result_reps", [])))
            self.reps.update(e.get("result_reps", []))
            for a in e["args"]:
                self.arg(a, refs)
        elif kind == "case":
            self.expr(e["scrut"], False, self_key, module, refs, defs)
            self.reps.update(e["binder"]["reps"])
            at = e["alt_type"]
            self.alt_types.add(at["t"])
            if at["t"] == "multi":
                self.multi_returns += 0  # consumption is counted at the producing return
            # a case binder of a primop result: remember what defined it
            if e["scrut"]["e"] == "op" and e["binder"]["reps"]:
                defs[canonical(e["binder"]["id"])] = e["scrut"]
            elif e["scrut"]["e"] == "lit":
                defs[canonical(e["binder"]["id"])] = e["scrut"]
            kinds = [alt["con"]["c"] for alt in e["alts"]]
            ordinary = [alt for alt in e["alts"] if alt["con"]["c"] not in ("default", "lit")
                        and "unboxed" not in self.p.constructors.get(canonical(alt["con"]["con"]), {})]
            if "default" in kinds and ("lit" in kinds or len(ordinary) >= 2):
                self.p04_cases += 1
            for alt in e["alts"]:
                c = alt["con"]["c"]
                if c == "default":
                    self.default_alts += 1
                elif c == "lit":
                    self.lit_alts += 1
                else:
                    self.data_alts += 1
                    con = alt["con"]["con"]
                    # See Note [B3 canonical once per ref].
                    akey = canonical(con)
                    if self.p.constructors.get(akey, {}).get("unboxed") != "tuple":
                        self.cons_matched[self.owner(con, module)].add(akey)
                for b in alt["binders"]:
                    self.reps.update(b["reps"])
                self.expr(alt["rhs"], tail, self_key, module, refs, defs)
        elif kind in ("let", "let-no-escape"):
            if kind == "let-no-escape":
                self.joins += len(e["binds"])
                if e["rec"]:
                    self.rec_joins += len(e["binds"])
            for b in e["binds"]:
                self.reps.update(b["binder"]["reps"])
                rhs = b["rhs"]
                if rhs["kind"] == "closure":
                    for a in rhs["args"]:
                        self.reps.update(a["reps"])
                    # A join body is in the tail position of its let; a local
                    # function body is the tail of that function. Self-recursion
                    # (P08) stays about the enclosing top-level binding.
                    body_tail = tail if kind == "let-no-escape" else True
                    nontails = self.self_nontail + self.nontail_calls
                    self.expr(rhs["body"], body_tail, self_key, module, refs, defs)
                    if kind == "let-no-escape" and e["rec"]:
                        join = canonical(b["binder"]["id"])
                        self.rec_join_bodies[join] = (self.rec_join_bodies.get(join, 0)
                                                      + self.self_nontail + self.nontail_calls - nontails)
                else:
                    self.cons_built[self.owner(rhs["con"], module)].add(canonical(rhs["con"]))
                    for a in rhs["args"]:
                        self.arg(a, refs)
            self.expr(e["body"], tail, self_key, module, refs, defs)
        elif kind == "tick":
            self.expr(e["body"], tail, self_key, module, refs, defs)

    def arg(self, a: dict, refs: list) -> None:
        if "var" in a:
            refs.append(a["var"])

    # --- §7.6 local known functions ---------------------------------------

    def local_known_functions(self, body: dict) -> None:
        """The largest set of `let` closures meeting freeze §7.6, in one top-level body."""
        candidates: dict[str, dict] = {}     # key -> closure rhs
        joins: dict[str, dict] = {}
        groups: list[list[str]] = []
        uses: dict[str, list[tuple[str, object]]] = {}   # key -> [(kind, detail)]

        def note(key: str, kind: str, detail=None) -> None:
            uses.setdefault(key, []).append((kind, detail))

        def visit(e: dict, owner_free: None = None) -> None:
            k = e["e"]
            if k == "app":
                note(canonical(e["fun"]), "app", len(e["args"]))
                for a in e["args"]:
                    if "var" in a:
                        note(canonical(a["var"]), "arg")
            elif k == "con":
                for a in e["args"]:
                    if "var" in a:
                        note(canonical(a["var"]), "field")
            elif k == "op":
                for a in e["args"]:
                    if "var" in a:
                        note(canonical(a["var"]), "arg")
            elif k == "case":
                visit(e["scrut"])
                for alt in e["alts"]:
                    visit(alt["rhs"])
            elif k in ("let", "let-no-escape"):
                if k == "let" and e["rec"]:
                    groups.append([canonical(b["binder"]["id"]) for b in e["binds"]])
                for b in e["binds"]:
                    key = canonical(b["binder"]["id"])
                    rhs = b["rhs"]
                    if rhs["kind"] == "closure":
                        if k == "let-no-escape":
                            joins[key] = rhs
                        elif rhs["update"] == "reentrant" and rhs["args"]:
                            candidates[key] = rhs
                        for fv in rhs["free"]:
                            note(canonical(fv), "free", key)
                        visit(rhs["body"])
                    else:
                        for a in rhs["args"]:
                            if "var" in a:
                                note(canonical(a["var"]), "field")
                visit(e["body"])
            elif k == "tick":
                visit(e["body"])

        visit(body)
        # Note [B3 single-pass LKF fixpoint]
        # Dropping a candidate from `chosen` is monotone: a key stays valid
        # only while its owners stay chosen, so dropping a key can only
        # invalidate the free variables named in the dropped key's own free
        # list, and never validates a previously-invalid key (`app` arities,
        # join owners and self references do not move). The greatest fixpoint
        # is therefore independent of removal order, so a worklist that
        # re-tests only the dropped key's free variables reaches exactly the
        # set the old repeated full sorted scans reached, with O(uses)
        # re-tests instead of O(passes * candidates).
        n_args = {key: len(rhs["args"]) for key, rhs in candidates.items()}
        free_of: dict[str, set[str]] = {key: set() for key in candidates}
        for key, rhs in candidates.items():
            for fv in rhs["free"]:
                fkey = canonical(fv)
                if fkey in free_of:
                    free_of[key].add(fkey)
        chosen = set(candidates)
        work = sorted(chosen)
        while work:
            key = work.pop()
            if key not in chosen:
                continue
            n = n_args[key]
            ok = True
            for kind, detail in uses.get(key, ()):
                if kind == "app" and detail == n:
                    continue
                if kind == "free" and (detail in joins or detail in chosen or detail == key):
                    continue
                ok = False
                break
            if not ok:
                chosen.discard(key)
                work.extend(sorted(free_of[key]))
        self.lkf.update(chosen)
        for g in groups:
            self.largest_local_group = max(self.largest_local_group, len([k for k in g if k in chosen]))

    # --- §7.1 well-formedness ---------------------------------------------

    def check_wellformed(self) -> None:
        for name, args, defs, result_reps in self.ops_with_args:
            if (floating_family(name) and not set(result_reps) <= FP_REPS
                    and name not in FP_TO_INTEGER and name not in LITERAL_ONLY_FP):
                self.wellformed.append(f"{name}: a floating value reaches an integer other than through "
                                       "castDoubleToWord64#, castFloatToWord32# or a comparison")
            lits = [a.get("lit") for a in args]
            if name in INT_DIVISION:
                divisor = lits[1] if len(lits) > 1 else None
                if not divisor or divisor.get("l") != "number" or divisor.get("value") in ("0", "-1"):
                    self.wellformed.append(f"{name}: divisor is not a literal other than 0 and -1")
            if name in SHIFTS:
                count = args[1] if len(args) > 1 else {}
                lit = count.get("lit")
                if lit:
                    if not (lit.get("l") == "number" and 0 <= int(lit["value"]) < SHIFTS[name]):
                        self.wellformed.append(f"{name}: literal shift count out of range")
                elif not self.masked(count, defs, SHIFTS[name] - 1):
                    self.wellformed.append(f"{name}: shift count is neither a literal nor masked")
            if name in LITERAL_ONLY_FP and any(l is None for l in lits):
                self.wellformed.append(f"{name}: takes a non-literal operand")
            if name in BOUNDED_FP:
                for a in args:
                    if not self.bounded(a, defs, 1):
                        self.wellformed.append(f"{name}: operand is not bounded by freeze §7.1")
                        break

    def masked(self, arg: dict, defs: dict, mask: int) -> bool:
        d = defs.get(canonical(arg.get("var", {})))
        if not d or d.get("e") != "op" or d["op"].get("name") not in ("andI#", "and#"):
            return False
        return any(a.get("lit", {}).get("value") == str(mask) for a in d["args"])

    def bounded(self, arg: dict, defs: dict, depth: int) -> bool:
        lit = arg.get("lit")
        if lit:
            return literal_bounded(lit)
        d = defs.get(canonical(arg.get("var", {})))
        if not d or d.get("e") != "op":
            return False
        name = d["op"].get("name")
        if name in INT_TO_FP:
            return True
        if name in BOUNDED_FP and depth > 0:
            return all(self.bounded(a, defs, depth - 1) for a in d["args"])
        return False

    # --- vector and categories -------------------------------------------

    def vector(self) -> dict:
        return {
            "primops": sorted(self.primops),
            "reps": sorted(self.reps),
            "alt_types": sorted(self.alt_types),
            "known_tail_calls": bucket(self.tail_calls + self.self_tail),
            "known_nontail_calls": bucket(self.nontail_calls + self.self_nontail),
            "join_points": bucket(self.joins),
            "recursive_join_points": bucket(self.rec_joins),
            "local_known_functions": bucket(len(self.lkf)),
            "largest_local_group": bucket(self.largest_local_group),
            "multi_value_returns": bucket(self.multi_returns),
            "constructors_same_module": bucket(len(self.cons_built["same"] | self.cons_matched["same"])),
            "constructors_other_module": bucket(len(self.cons_built["module"] | self.cons_matched["module"])),
            "constructors_other_unit": bucket(len(self.cons_built["unit"] | self.cons_matched["unit"])),
            "modules": bucket(len(self.modules_used)),
        }

    def categories(self) -> list[str]:
        cats = []
        if self.primops & P01_PRIMOPS:
            cats.append("P01")
        if self.primops & P02_PRIMOPS:
            cats.append("P02")
        if self.reps & NARROW_REPS:
            cats.append("P03")
        if self.p04_cases:
            cats.append("P04")
        if self.cons_built["same"] and self.cons_matched["same"]:
            cats.append("P05")
        if self.cons_built["unit"] and self.cons_matched["unit"]:
            cats.append("P06")
        if self.tail_calls + self.nontail_calls:
            cats.append("P07")
        if self.self_tail + self.self_nontail:
            cats.append("P08")
        if self.rec_joins:
            cats.append("P09")
        if self.lkf:
            cats.append("P10")
        if self.multi_returns and "multi" in self.alt_types:
            cats.append("P11")
        if len(self.modules_used) >= 2:
            cats.append("P12")
        return cats

    def r2(self) -> bool:
        return bool(self.cons_built["module"] & self.cons_matched["module"])


# §7.5: the feature-vector components each category's predicate names. P04's
# default, literal and algebraic alternatives appear in the vector as
# `alt_types`; P11's multi-value alternative as `alt_types` too.
NAMED_COMPONENTS = {
    "P01": ("primops",), "P02": ("primops",), "P03": ("reps",), "P04": ("alt_types",),
    "P05": ("constructors_same_module",), "P06": ("constructors_other_unit",),
    "P07": ("known_tail_calls", "known_nontail_calls"), "P08": ("known_tail_calls", "known_nontail_calls"),
    "P09": ("recursive_join_points",), "P10": ("local_known_functions",),
    "P11": ("multi_value_returns", "alt_types"), "P12": ("modules",),
}


def within_category(category: str, a: dict, b: dict) -> str:
    """How two programs of one category differ at one level (freeze §7.5).

    `named`: in a component the category's predicate names. `primops`: only in
    the primop set, the declared bound of freeze review round 3. `same`:
    neither, so the pair does not meet §7.5.
    """
    if any(a[k] != b[k] for k in NAMED_COMPONENTS[category]):
        return "named"
    return "primops" if a["primops"] != b["primops"] else "same"


def classify(entry: str, docs_by_level: dict[str, list[dict]], reference: dict[str, list[str]]) -> dict:
    module, _, name = entry.rpartition(".")
    verdict: dict = {"entry": entry, "levels": {}}
    confirmed = None
    for level in LEVELS:
        prog = Program(docs_by_level[level], level, reference[level])
        w = Walk(prog)
        w.run(prog.entry(module, name))
        w.check_wellformed()
        cats = w.categories()
        verdict["levels"][level] = {
            "categories": cats,
            "vector": w.vector(),
            "local_known_functions": sorted(w.lkf),
            "r2": w.r2(),
            "wellformed_errors": sorted(set(w.wellformed)),
        }
        confirmed = set(cats) if confirmed is None else confirmed & set(cats)
    verdict["categories_at_both_levels"] = sorted(confirmed or [])
    verdict["r2_at_both_levels"] = all(verdict["levels"][lv]["r2"] for lv in LEVELS)
    return verdict


def loops(entry: str, docs_by_level: dict[str, list[dict]]) -> dict:
    """Freeze §9: per level, the loop bodies reachable from `entry`.

    `functions` maps every top-level function that tail-calls itself to the
    number of non-tail known calls in its body; `joins` maps every recursive
    join point to the number of non-tail known calls in its body (a nested
    loop's calls count in the loops around it too); `self_nontail` counts
    non-tail self calls. A jump to a join point is not a call. Local known
    functions are not looked inside. Documents are checked against their own
    `opt_flags`, as the audit does; `classify` checks them against a reference.
    """
    module, _, name = entry.rpartition(".")
    out = {}
    for level in LEVELS:
        docs = docs_by_level[level]
        w = Walk(Program(docs, level, docs[0]["opt_flags"]))
        w.run(w.p.entry(module, name))
        out[level] = {
            "functions": {k: v["nontail"] for k, v in sorted(w.bodies.items()) if v["self_tail"]},
            "joins": dict(sorted(w.rec_join_bodies.items())),
            "self_nontail": w.self_nontail,
        }
    return out


PRAGMA = re.compile(r"\{-#\s*OPTIONS(_GHC)?\b", re.I)


def scan_pragmas(sources: list[Path]) -> list[str]:
    """Modules that carry an OPTIONS or OPTIONS_GHC pragma (freeze §7.1)."""
    return sorted(str(p) for p in sources if PRAGMA.search(p.read_text(encoding="utf-8", errors="replace")))


def main(argv: list[str]) -> int:
    entry = reference_path = None
    docs: dict[str, list[dict]] = {}
    level = None
    it = iter(argv)
    try:
        for a in it:
            if a == "--entry":
                entry = next(it)
            elif a == "--reference":
                reference_path = next(it)
            elif a == "--level":
                level = next(it)
                if level not in LEVELS:
                    raise ValueError(level)
                docs[level] = []
            elif level:
                docs[level].append(json.loads(Path(a).read_bytes()))
            else:
                raise ValueError(a)
    except (StopIteration, ValueError) as e:
        print(f"usage error: {e}", file=sys.stderr)
        return 2
    if not entry or not reference_path or set(docs) != set(LEVELS):
        print("usage: goal0005_classify.py --entry M.entry --reference REF.json --level -O0 DOC... --level -O1 DOC...",
              file=sys.stderr)
        return 2
    reference = json.loads(Path(reference_path).read_bytes())
    try:
        print(canonical(classify(entry, docs, reference)))
    except Refused as e:
        print(f"refused: {e}", file=sys.stderr)
        return 3
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
