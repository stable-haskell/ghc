#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""SPEC-GEN slice S2b gate: move-only class-bytes golden + SG3-7 arm.

Proves the S2b move (handlers onto per-family classes, emitters onto
per-family ``emitters()``, shared helpers into ``EmitterSupport``) is
behavior-identical:

- **Emitter golden:** every production ``Primops`` emitter (372) emits
  byte-identical class bytes, and every refusing emitter (12) refuses
  with the identical message, as the committed golden. Emitters run
  with non-identity slot arrays (TT1-2/TT2-1), so a hardcoded-slot
  mutant emits different bytes instead of colliding with the golden.
- **Compile golden:** every JSTG fixture (15, incl. the stable H1Bad
  refusal) plus the generated per-key corpus (21) compiles to
  byte-identical class + manifest entries.
- **SG3-7 arm:** the combined corpus reaches every live handler-registry
  key in tail AND non-tail position, measured with a test-only
  instrumented tree copy (logging patch, never committed).

The golden (``s2b_golden.json``) was generated from base ``9177d080``
via ``test_spec_gen_s2b.py --regen <base-tree>``; see the READY. Three
in-test single-hunk wrong-move mutants (one emitter, two handlers)
prove each golden arm bites.
"""
from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
import unittest.mock
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FAMILIES = ROOT / "primops" / "families"
TABLE = ROOT / "primops" / "generated" / "table.jsonl"
SRC_ROOT = ROOT / "jvm" / "compiler" / "src"
RTS_ROOT = ROOT / "jvm" / "rts" / "src"
FIXTURES = ROOT / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler" / "fixtures"
GOLDEN = Path(__file__).resolve().parent / "s2b_golden.json"

sys.path.insert(0, str(ROOT / "scripts"))
import spec_gen  # noqa: E402

# ---------------------------------------------------------------------------
# Corpus-B generator: per-key tail / non-tail JSTG docs.
# ---------------------------------------------------------------------------

SHORT = {"takeMVar#": "Take", "readMVar#": "Read", "putMVar#": "Put",
         "catch#": "Catch", "maskAsyncExceptions#": "MaskA",
         "maskUninterruptible#": "MaskU", "unmaskAsyncExceptions#": "Unmask",
         "atomically#": "Atom", "retry#": "Retry", "catchRetry#": "CatchRetry",
         "dataToTagSmall#": "TagS", "dataToTagLarge#": "TagL",
         "tagToEnum#": "TagEnum", "annotateStack#": "Annotate",
         "whereFrom#": "WhereFrom", "unpackClosure#": "Unpack",
         "compactContains#": "CompactContains",
         "compactContainsAny#": "CompactContainsAny",
         "compactGetFirstBlock#": "CompactFirstBlock",
         "compactGetNextBlock#": "CompactNextBlock",
         "compactAllocateBlock#": "CompactAllocBlock",
         "compactFixupPointers#": "CompactFixup",
         "compactAdd#": "CompactAdd",
         "compactAddWithSharing#": "CompactAddSharing",
         "anyToAddr#": "AnyToAddr", "addrToAny#": "AddrToAny",
         "getApStackVal#": "ApStackVal",
         "setThreadAllocationCounter#": "AllocCounter",
         "setOtherThreadAllocationCounter#": "AllocCounterOther",
         "newBCO#": "NewBCO", "mkApUpd0#": "MkApUpd0",
         "catchSTM#": "CatchSTM", "closureSize#": "ClosureSize",
         "control0#": "Control0", "prompt#": "Prompt"}

# key -> (closure args [(name, rep)], op arg names in order with None = void#,
#         result_reps, closure type_reps)
TAILS: dict[str, tuple[list, list, list, list]] = {
    "takeMVar#": ([("mv", "unlifted")], ["mv", None], ["lifted"], ["lifted"]),
    "readMVar#": ([("mv", "unlifted")], ["mv", None], ["lifted"], ["lifted"]),
    "putMVar#": ([("mv", "unlifted"), ("v", "lifted")], ["mv", "v", None], [], []),
    "catch#": ([("io", "lifted"), ("h", "lifted")], ["io", "h", None],
               ["lifted"], ["lifted"]),
    "maskAsyncExceptions#": ([("action", "lifted")], ["action", None],
                             ["lifted"], ["lifted"]),
    "maskUninterruptible#": ([("action", "lifted")], ["action", None],
                             ["lifted"], ["lifted"]),
    "unmaskAsyncExceptions#": ([("action", "lifted")], ["action", None],
                               ["lifted"], ["lifted"]),
    "atomically#": ([("action", "lifted")], ["action", None], ["lifted"], ["lifted"]),
    "annotateStack#": ([("ann", "lifted"), ("act", "lifted")], ["ann", "act", None],
                       ["lifted"], ["lifted"]),
    "retry#": ([("dummy", "int")], [None], ["lifted"], ["lifted"]),
    "catchRetry#": ([("l", "lifted"), ("r", "lifted")], ["l", "r", None],
                    ["lifted"], ["lifted"]),
    "dataToTagSmall#": ([("x", "lifted")], ["x"], ["int"], ["int"]),
    "dataToTagLarge#": ([("x", "lifted")], ["x"], ["int"], ["int"]),
    "tagToEnum#": ([("t", "int")], ["t"], ["lifted"], ["lifted"]),
    # S2B coverage extension: every remaining live handler key. Shapes mirror
    # the registered Spec rows (arg reps in order, None = void State#;
    # result_reps carry only the physical lanes, VOID elided per the
    # normalized Reader form). Multi-result tails carry type_reps = res
    # (the deRefWeak# precedent); void-result tails carry [] (delay#).
    "whereFrom#": ([("c", "lifted"), ("o", "addr")], ["c", "o", None],
                  ["int"], ["int"]),
    "unpackClosure#": ([("x", "lifted")], ["x"],
                       ["addr", "unlifted", "unlifted"],
                       ["addr", "unlifted", "unlifted"]),
    "compactContains#": ([("c", "unlifted"), ("x", "lifted")],
                         ["c", "x", None], ["int"], ["int"]),
    "compactContainsAny#": ([("x", "lifted")], ["x", None], ["int"], ["int"]),
    "compactGetFirstBlock#": ([("c", "unlifted")], ["c", None],
                              ["addr", "word"], ["addr", "word"]),
    "compactGetNextBlock#": ([("c", "unlifted"), ("b", "addr")],
                             ["c", "b", None], ["addr", "word"],
                             ["addr", "word"]),
    "compactAllocateBlock#": ([("sz", "word"), ("blk", "addr")],
                              ["sz", "blk", None], ["addr"], ["addr"]),
    "compactFixupPointers#": ([("f", "addr"), ("t", "addr")],
                              ["f", "t", None], ["unlifted", "addr"],
                              ["unlifted", "addr"]),
    "compactAdd#": ([("c", "unlifted"), ("x", "lifted")], ["c", "x", None],
                  ["lifted"], ["lifted"]),
    "compactAddWithSharing#": ([("c", "unlifted"), ("x", "lifted")],
                               ["c", "x", None], ["lifted"], ["lifted"]),
    "anyToAddr#": ([("x", "lifted")], ["x", None], ["addr"], ["addr"]),
    "addrToAny#": ([("a", "addr")], ["a"], ["boxed"], ["boxed"]),
    "getApStackVal#": ([("x", "lifted"), ("i", "int")], ["x", "i"],
                      ["int", "lifted"], ["int", "lifted"]),
    "setThreadAllocationCounter#": ([("v", "int64")], ["v", None], [], []),
    "setOtherThreadAllocationCounter#": ([("v", "int64"), ("t", "unlifted")],
                                         ["v", "t", None], [], []),
    "newBCO#": ([("b1", "unlifted"), ("b2", "unlifted"), ("b3", "unlifted"),
                 ("n", "int"), ("b4", "unlifted")],
                ["b1", "b2", "b3", "n", "b4", None],
                ["unlifted"], ["unlifted"]),
    "mkApUpd0#": ([("b", "unlifted")], ["b"], ["lifted"], ["lifted"]),
    "catchSTM#": ([("a", "lifted"), ("h", "lifted")], ["a", "h", None],
                 ["lifted"], ["lifted"]),
    "closureSize#": ([("x", "lifted")], ["x"], ["int"], ["int"]),
    "control0#": ([("t", "unlifted"), ("h", "lifted")], ["t", "h", None],
                 ["lifted"], ["lifted"]),
    "prompt#": ([("t", "unlifted"), ("a", "lifted")], ["t", "a", None],
               ["lifted"], ["lifted"]),
}

# key -> (extra entry args, op arg names); take/read/put non-tail come from
# the committed Bc fixtures, so only the remaining eight are generated.
NONTAILS: dict[str, tuple[list, list]] = {
    "catch#": ([("io", "lifted"), ("h", "lifted")], ["io", "h", None]),
    "maskAsyncExceptions#": ([("action", "lifted")], ["action", None]),
    "maskUninterruptible#": ([("action", "lifted")], ["action", None]),
    "unmaskAsyncExceptions#": ([("action", "lifted")], ["action", None]),
    "atomically#": ([("action", "lifted")], ["action", None]),
    "annotateStack#": ([("ann", "lifted"), ("act", "lifted")], ["ann", "act", None]),
    "retry#": ([], [None]),
    "catchRetry#": ([("l", "lifted"), ("r", "lifted")], ["l", "r", None]),
    "tagToEnum#": ([("t", "int")], ["t"]),
    # S2B coverage extension: lifted-result handlers join the BcTake clone.
    # control0#'s non-tail bundle check passes here: the clone's multi case
    # binds one lifted binder, equal to the op's one lifted result.
    "catchSTM#": ([("a", "lifted"), ("h", "lifted")], ["a", "h", None]),
    "prompt#": ([("t", "unlifted"), ("a", "lifted")], ["t", "a", None]),
    "control0#": ([("t", "unlifted"), ("h", "lifted")], ["t", "h", None]),
    "compactAdd#": ([("c", "unlifted"), ("x", "lifted")], ["c", "x", None]),
    "compactAddWithSharing#": ([("c", "unlifted"), ("x", "lifted")],
                               ["c", "x", None]),
    "mkApUpd0#": ([("b", "unlifted")], ["b"]),
}

# dataToTag keys return Int#, so their non-tail docs are minimal
# prim-Int# case docs (the BcTake clone's scrutinee position is lifted).
TAG_NONTAILS: tuple[str, ...] = ("dataToTagSmall#", "dataToTagLarge#")

# S2B coverage extension, non-tail tables for the remaining result shapes.
# key -> (closure args, op arg names with None = void#).
PRIMINT_NONTAILS: dict[str, tuple[list, list]] = {
    "whereFrom#": ([("c", "lifted"), ("o", "addr")], ["c", "o", None]),
    "closureSize#": ([("x", "lifted")], ["x"]),
    "compactContains#": ([("c", "unlifted"), ("x", "lifted")],
                         ["c", "x", None]),
    "compactContainsAny#": ([("x", "lifted")], ["x", None]),
}

# key -> (closure args, op arg names, result reps). Single non-lifted
# result: BcTake clone with binder reps adjusted (the weak single-result
# precedent; the clone's rhs ignores the binder, so any rep fits).
SINGLE_CLONE_NONTAILS: dict[str, tuple[list, list, list]] = {
    "compactAllocateBlock#": ([("sz", "word"), ("blk", "addr")],
                              ["sz", "blk", None], ["addr"]),
    "anyToAddr#": ([("x", "lifted")], ["x", None], ["addr"]),
    "newBCO#": ([("b1", "unlifted"), ("b2", "unlifted"), ("b3", "unlifted"),
                 ("n", "int"), ("b4", "unlifted")],
                ["b1", "b2", "b3", "n", "b4", None], ["unlifted"]),
    "addrToAny#": ([("a", "addr")], ["a"], ["boxed"]),
}

# key -> (closure args, op arg names, result reps, rhs from first binder).
# Two results: minimal multi-case over (#,#) (the deRefWeak# precedent).
# Only getApStackVal# feeds its rhs from a binder (its Int# lane, exactly
# like deRefWeak#); the others return n +# 100 from an entry param.
PAIR_NONTAILS: dict[str, tuple[list, list, list, bool]] = {
    "compactGetFirstBlock#": ([("c", "unlifted")], ["c", None],
                              ["addr", "word"], False),
    "compactGetNextBlock#": ([("c", "unlifted"), ("b", "addr")],
                             ["c", "b", None], ["addr", "word"], False),
    "compactFixupPointers#": ([("f", "addr"), ("t", "addr")],
                              ["f", "t", None], ["unlifted", "addr"],
                              False),
    "getApStackVal#": ([("x", "lifted"), ("i", "int")], ["x", "i"],
                      ["int", "lifted"], True),
}

# key -> (closure args, op arg names, result reps). Three results: minimal
# multi-case over the unboxed triple (no admission-visible constraint
# beyond the PR-3 binder count, which matches resultSlots).
TRIPLE_NONTAILS: dict[str, tuple[list, list, list]] = {
    "unpackClosure#": ([("x", "lifted")], ["x"],
                       ["addr", "unlifted", "unlifted"]),
}

# key -> (closure args, op arg names). No non-void results: multi-arity-0
# case with one binderless default alt (the delay# precedent).
VOID_NONTAILS: dict[str, tuple[list, list]] = {
    "setThreadAllocationCounter#": ([("v", "int64")], ["v", None]),
    "setOtherThreadAllocationCounter#": ([("v", "int64"), ("t", "unlifted")],
                                         ["v", "t", None]),
}

EXPECTED_GENERATED = sorted(
    [f"S2b{SHORT[k]}T.jstg.json" for k in TAILS]
    + [f"S2b{SHORT[k]}NT.jstg.json" for k in NONTAILS]
    + [f"S2b{SHORT[k]}NT.jstg.json" for k in TAG_NONTAILS]
    + [f"S2b{SHORT[k]}NT.jstg.json" for k in PRIMINT_NONTAILS]
    + [f"S2b{SHORT[k]}NT.jstg.json" for k in SINGLE_CLONE_NONTAILS]
    + [f"S2b{SHORT[k]}NT.jstg.json" for k in PAIR_NONTAILS]
    + [f"S2b{SHORT[k]}NT.jstg.json" for k in TRIPLE_NONTAILS]
    + [f"S2b{SHORT[k]}NT.jstg.json" for k in VOID_NONTAILS]
)

VOID_ID = {"entity": "binding", "module": "GHC.Internal.Prim", "name": "void#",
           "ns": "v", "unit": "ghc-internal"}


def _void_var() -> dict:
    return {"var": dict(VOID_ID)}


# tagToEnum# sites carry result_tycon (V6.6) plus the tycon/constructor
# tables the lowering resolves (Bool, the minimal enumeration; shapes mirror
# tests/primops/fixtures/tagtoenum-bool-O0.jstg.json).
TAGTOENUM_BOOL_TYCON = {"entity": "tycon", "module": "GHC.Internal.Types",
                        "name": "Bool", "ns": "t", "unit": "ghc-internal"}


def _tagtoenum_bool_tables() -> tuple[list, list]:
    false = {"entity": "constructor", "module": "GHC.Internal.Types",
             "name": "False", "ns": "d", "unit": "ghc-internal"}
    true = {"entity": "constructor", "module": "GHC.Internal.Types",
            "name": "True", "ns": "d", "unit": "ghc-internal"}
    tycon = dict(TAGTOENUM_BOOL_TYCON)
    tycons = [{"constructors": [{"id": dict(false), "tag": 1},
                               {"id": dict(true), "tag": 2}],
               "id": dict(tycon)}]
    cons = [{"field_reps": [], "id": dict(false), "rep_arity": 0, "tag": 1,
             "tycon": dict(tycon)},
            {"field_reps": [], "id": dict(true), "rep_arity": 0, "tag": 2,
             "tycon": dict(tycon)}]
    return tycons, cons


def _attach_tagtoenum_tables(doc: dict, op: dict) -> None:
    """Attach result_tycon + Bool tables to a tagToEnum# doc (TAGTOENUM-FIX TC-R1)."""
    op["result_tycon"] = dict(TAGTOENUM_BOOL_TYCON)
    tycons, cons = _tagtoenum_bool_tables()
    doc["tycons"] = list(doc.get("tycons", [])) + tycons
    doc["constructors"] = list(doc.get("constructors", [])) + cons


def _gen_base_doc(module: str, skeleton: dict) -> dict:
    d = {k: skeleton[k] for k in
         ("format", "opt", "opt_flags", "producer", "profile", "version")}
    d.update({
        "bindings": [],
        "constructors": [],
        "externals": [{"arity": 0, "details": "other", "id": dict(VOID_ID),
                       "lf": "absent", "reps": []}],
        "interface": {"hash": "00" * 16, "imports": []},
        "module": {"name": module, "unit": "main"},
        "requires": [],
        "tycons": [],
    })
    return d


def _gen_entry(module: str, args: list, body: dict, type_reps: list) -> dict:
    return {
        "binds": [{
            "binder": {"exported": True,
                       "id": {"entity": "binding", "module": module,
                              "name": "entry", "ns": "v", "unit": "main"},
                       "reps": ["lifted"]},
            "rhs": {"args": [{"id": {"entity": "binding", "name": n, "ns": "v",
                                     "ord": i},
                              "reps": [r]} for i, (n, r) in enumerate(args)],
                    "body": body, "ccs": "dont-care", "free": [],
                    "kind": "closure", "type_reps": type_reps,
                    "update": "reentrant"}}],
        "kind": "bind", "rec": False}


def _gen_op(name: str, arg_names: list, ords: dict, result_reps: list) -> dict:
    args = []
    for a in arg_names:
        if a is None:
            args.append(_void_var())
        else:
            args.append({"var": {"entity": "binding", "name": a, "ns": "v",
                                 "ord": ords[a]}})
    return {"args": args, "e": "op", "op": {"k": "primop", "name": name},
            "result_reps": result_reps}


def _find_op(e, name: str):
    if isinstance(e, dict):
        if e.get("e") == "op" and e.get("op", {}).get("name") == name:
            return e
        for v in e.values():
            r = _find_op(v, name)
            if r is not None:
                return r
    elif isinstance(e, list):
        for x in e:
            r = _find_op(x, name)
            if r is not None:
                return r
    return None


def _write_doc(path: Path, doc: dict) -> None:
    # The Json reader takes compact form only (no whitespace).
    path.write_text(json.dumps(doc, sort_keys=True, separators=(",", ":")),
                    encoding="utf-8")


def _gen_tag_nontail_doc(module: str, key: str, skeleton: dict) -> dict:
    """Minimal prim-Int# case doc with the dataToTag op as scrutinee."""
    d = _gen_base_doc(module, skeleton)
    op = {"args": [{"var": {"entity": "binding", "name": "x", "ns": "v",
                             "ord": 0}}],
          "e": "op", "op": {"k": "primop", "name": key},
          "result_reps": ["int"]}
    plus = {"args": [{"var": {"entity": "binding", "name": "n", "ns": "v",
                              "ord": 1}},
                     {"lit": {"l": "number", "type": "int", "value": "100"}}],
            "e": "op", "op": {"k": "primop", "name": "+#"},
            "result_reps": ["int"]}
    body = {"alt_type": {"rep": "int", "t": "prim"},
            "alts": [{"binders": [], "con": {"c": "default"}, "rhs": plus},
                     {"binders": [],
                      "con": {"c": "lit",
                              "lit": {"l": "number", "type": "int",
                                      "value": "0"}},
                      "rhs": plus}],
            "binder": {"id": {"entity": "binding", "name": "ds", "ns": "v",
                              "ord": 0},
                       "reps": ["int"]},
            "e": "case", "scrut": op}
    d["bindings"] = [_gen_entry(module, [("x", "lifted"), ("n", "int")],
                                body, ["int"])]
    return d


def _gen_plus_rhs(var_name: str, var_ord: int) -> dict:
    """``var +# 100`` over an entry Int# param.

    The rhs for non-tail cases whose binders carry no Int# lane (the
    case binds the scrutinee results; the rhs need not use them).
    """
    return {"args": [{"var": {"entity": "binding", "name": var_name, "ns": "v",
                              "ord": var_ord}},
                     {"lit": {"l": "number", "type": "int", "value": "100"}}],
            "e": "op", "op": {"k": "primop", "name": "+#"},
            "result_reps": ["int"]}


def _gen_primint_nontail_doc(module: str, key: str, args: list,
                             op_args: list, skeleton: dict) -> dict:
    """Minimal prim-Int# case doc with the Int#-result op as scrutinee
    (generalized _gen_tag_nontail_doc: arbitrary entry args plus the (n,
    Int#) rhs param)."""
    d = _gen_base_doc(module, skeleton)
    full_args = list(args) + [("n", "int")]
    ords = {n: i for i, (n, _r) in enumerate(full_args)}
    op = _gen_op(key, op_args, ords, ["int"])
    body = {"alt_type": {"rep": "int", "t": "prim"},
            "alts": [{"binders": [], "con": {"c": "default"},
                      "rhs": _gen_plus_rhs("n", ords["n"])},
                     {"binders": [],
                      "con": {"c": "lit",
                              "lit": {"l": "number", "type": "int",
                                      "value": "0"}},
                      "rhs": _gen_plus_rhs("n", ords["n"])}],
            "binder": {"id": {"entity": "binding", "name": "ds", "ns": "v",
                              "ord": 0},
                       "reps": ["int"]},
            "e": "case", "scrut": op}
    d["bindings"] = [_gen_entry(module, full_args, body, ["int"])]
    return d


def _gen_single_clone_nontail_doc(module: str, key: str, args: list,
                                  op_args: list, res: list,
                                  skeleton: dict) -> dict:
    """BcTake clone with the scrutinee op swapped and binder reps adjusted
    (the weak single-result precedent; the clone's rhs ignores the binder,
    so any single rep fits)."""
    text = json.dumps(skeleton, sort_keys=True, separators=(",", ":"))
    text = text.replace("BcTake", module)
    text = text.replace("426354616b65", module.encode().hex())
    d = json.loads(text)
    entry = None
    for b in d["bindings"]:
        for bind in b.get("binds", []):
            if bind["binder"]["id"].get("name") == "entry":
                entry = bind
    assert entry is not None, module
    base_ord = len(entry["rhs"]["args"])
    ords = {}
    for n, (an, ar) in zip(range(base_ord, base_ord + len(args)), args):
        entry["rhs"]["args"].append(
            {"id": {"entity": "binding", "name": an, "ns": "v", "ord": n},
             "reps": [ar]})
        ords[an] = n
    op = _find_op(entry["rhs"], "takeMVar#")
    assert op is not None, module
    op["op"]["name"] = key
    op["args"] = [_void_var() if a is None else
                  {"var": {"entity": "binding", "name": a, "ns": "v",
                           "ord": ords[a]}}
                  for a in op_args]
    op["result_reps"] = list(res)
    case = _find_case_by_scrut(d, key)
    assert case is not None, module
    case["binder"]["reps"] = list(res)
    for alt in case.get("alts", []):
        for b in alt.get("binders", []):
            b["reps"] = list(res)
    return d


def _gen_pair_nontail_doc(module: str, key: str, args: list, op_args: list,
                           res: list, rhs_from_binder: bool,
                           skeleton: dict) -> dict:
    """Minimal multi-case over (#,#) with the two-result op as scrutinee
    (the deRefWeak# precedent)."""
    d = _gen_base_doc(module, skeleton)
    d["constructors"] = [_tuple2_cons()]
    con = {"entity": "constructor", "module": "GHC.Internal.Types",
           "name": "(#,#)", "ns": "d", "unit": "ghc-internal"}
    if rhs_from_binder:
        assert res == ["int", "lifted"], (module, res)
        ords = {n: i for i, (n, _r) in enumerate(args)}
        op = _gen_op(key, op_args, ords, res)
        body = {"alt_type": {"arity": 2, "t": "multi"},
                "alts": [{"binders": [
                    {"id": {"entity": "binding", "name": "ipvF",
                           "ns": "v", "ord": 1},
                     "reps": ["int"]},
                    {"id": {"entity": "binding", "name": "ipvV",
                           "ns": "v", "ord": 0},
                     "reps": ["lifted"]}],
                    "con": {"c": "data", "con": dict(con)},
                    "rhs": _gen_plus_rhs("ipvF", 1)}],
                "binder": {"id": {"entity": "binding", "name": "ds",
                                  "ns": "v", "ord": 1},
                           "reps": list(res)},
                "e": "case", "scrut": op}
        d["bindings"] = [_gen_entry(module, args, body, ["int"])]
        return d
    full_args = list(args) + [("n", "int")]
    ords = {n: i for i, (n, _r) in enumerate(full_args)}
    op = _gen_op(key, op_args, ords, res)
    body = {"alt_type": {"arity": 2, "t": "multi"},
            "alts": [{"binders": [
                {"id": {"entity": "binding", "name": f"b{i}", "ns": "v",
                       "ord": 0},
                 "reps": [r]} for i, r in enumerate(res)],
                "con": {"c": "data", "con": dict(con)},
                "rhs": _gen_plus_rhs("n", ords["n"])}],
            "binder": {"id": {"entity": "binding", "name": "ds", "ns": "v",
                              "ord": 0},
                       "reps": list(res)},
            "e": "case", "scrut": op}
    d["bindings"] = [_gen_entry(module, full_args, body, ["int"])]
    return d


def _tuple3_cons() -> dict:
    return {"id": {"entity": "constructor", "module": "GHC.Internal.Types",
                   "name": "(#,,#)", "ns": "d", "unit": "ghc-internal"},
            "rep_arity": 3, "tag": 1,
            "tycon": {"entity": "tycon", "module": "GHC.Internal.Types",
                      "name": "(#,,#)", "ns": "t", "unit": "ghc-internal"},
            "unboxed": "tuple"}


def _gen_triple_nontail_doc(module: str, key: str, args: list,
                            op_args: list, res: list,
                            skeleton: dict) -> dict:
    """Minimal multi-case over the unboxed triple with the three-result op
    as scrutinee (the pair shape widened to three binders)."""
    assert len(res) == 3, (module, res)
    d = _gen_base_doc(module, skeleton)
    d["constructors"] = [_tuple3_cons()]
    full_args = list(args) + [("n", "int")]
    ords = {n: i for i, (n, _r) in enumerate(full_args)}
    op = _gen_op(key, op_args, ords, res)
    body = {"alt_type": {"arity": 3, "t": "multi"},
            "alts": [{"binders": [
                {"id": {"entity": "binding", "name": f"b{i}", "ns": "v",
                       "ord": 0},
                 "reps": [r]} for i, r in enumerate(res)],
                "con": {"c": "data",
                        "con": {"entity": "constructor",
                                "module": "GHC.Internal.Types",
                                "name": "(#,,#)", "ns": "d",
                                "unit": "ghc-internal"}},
                "rhs": _gen_plus_rhs("n", ords["n"])}],
            "binder": {"id": {"entity": "binding", "name": "ds", "ns": "v",
                              "ord": 0},
                       "reps": list(res)},
            "e": "case", "scrut": op}
    d["bindings"] = [_gen_entry(module, full_args, body, ["int"])]
    return d


def _gen_void_nontail_doc(module: str, key: str, args: list,
                          op_args: list, skeleton: dict) -> dict:
    """Minimal multi-arity-0 case doc with the void-result op as scrutinee
    (the delay# precedent: one binderless default alt)."""
    d = _gen_base_doc(module, skeleton)
    full_args = list(args) + [("n", "int")]
    ords = {n: i for i, (n, _r) in enumerate(full_args)}
    op = _gen_op(key, op_args, ords, [])
    body = {"alt_type": {"arity": 0, "t": "multi"},
            "alts": [{"binders": [], "con": {"c": "default"},
                      "rhs": _gen_plus_rhs("n", ords["n"])}],
            "binder": {"id": {"entity": "binding", "name": "ds", "ns": "v",
                              "ord": 0},
                       "reps": []},
            "e": "case", "scrut": op}
    d["bindings"] = [_gen_entry(module, full_args, body, ["int"])]
    return d


def generate_corpus(root: Path, outdir: Path) -> list[str]:
    """Generate corpus B (per-key tail/non-tail docs) under outdir.

    Tail docs are minimal single-closure modules; non-tail docs clone the
    BcTake entry (proven case shape) with the scrutinee op swapped, except
    the Int#-result dataToTag keys, which get minimal prim-Int# case docs.
    The S2B coverage extension adds minimal prim-Int# docs for the other
    Int# results, binder-rep-adjusted BcTake clones for single non-lifted
    results, minimal multi-cases over (#,#) / the unboxed triple for
    two-/three-result ops, and minimal multi-arity-0 docs for void
    results. Returns the sorted filenames.
    """
    skeleton = json.loads(
        (root / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
         / "fixtures" / "mvar-block-cont" / "BcTake.jstg.json").read_text(
             encoding="utf-8"))
    names: list[str] = []
    for key, (args, op_args, res, ty) in TAILS.items():
        mod = f"S2b{SHORT[key]}T"
        d = _gen_base_doc(mod, skeleton)
        ords = {n: i for i, (n, _r) in enumerate(args)}
        op = _gen_op(key, op_args, ords, res)
        d["bindings"] = [_gen_entry(mod, args, op, ty)]
        if key == "tagToEnum#":
            _attach_tagtoenum_tables(d, op)
        _write_doc(outdir / f"{mod}.jstg.json", d)
        names.append(f"{mod}.jstg.json")
    for key, (extra_args, op_args) in NONTAILS.items():
        mod = f"S2b{SHORT[key]}NT"
        text = json.dumps(skeleton, sort_keys=True, separators=(",", ":"))
        text = text.replace("BcTake", mod)
        text = text.replace("426354616b65", mod.encode().hex())
        d = json.loads(text)
        entry = None
        for b in d["bindings"]:
            for bind in b.get("binds", []):
                if bind["binder"]["id"].get("name") == "entry":
                    entry = bind
        assert entry is not None, mod
        base_ord = len(entry["rhs"]["args"])
        ords = {}
        for n, (an, ar) in zip(range(base_ord, base_ord + len(extra_args)),
                               extra_args):
            entry["rhs"]["args"].append(
                {"id": {"entity": "binding", "name": an, "ns": "v", "ord": n},
                 "reps": [ar]})
            ords[an] = n
        op = _find_op(entry["rhs"], "takeMVar#")
        assert op is not None, mod
        op["op"]["name"] = key
        op["args"] = [_void_var() if a is None else
                      {"var": {"entity": "binding", "name": a, "ns": "v",
                               "ord": ords[a]}}
                      for a in op_args]
        assert op["result_reps"] == ["lifted"], (mod, op["result_reps"])
        if key == "tagToEnum#":
            _attach_tagtoenum_tables(d, op)
        _write_doc(outdir / f"{mod}.jstg.json", d)
        names.append(f"{mod}.jstg.json")
    for key in TAG_NONTAILS:
        mod = f"S2b{SHORT[key]}NT"
        d = _gen_tag_nontail_doc(mod, key, skeleton)
        _write_doc(outdir / f"{mod}.jstg.json", d)
        names.append(f"{mod}.jstg.json")
    for key, (args, op_args) in PRIMINT_NONTAILS.items():
        mod = f"S2b{SHORT[key]}NT"
        d = _gen_primint_nontail_doc(mod, key, args, op_args, skeleton)
        _write_doc(outdir / f"{mod}.jstg.json", d)
        names.append(f"{mod}.jstg.json")
    for key, (args, op_args, res) in SINGLE_CLONE_NONTAILS.items():
        mod = f"S2b{SHORT[key]}NT"
        d = _gen_single_clone_nontail_doc(mod, key, args, op_args, res,
                                          skeleton)
        _write_doc(outdir / f"{mod}.jstg.json", d)
        names.append(f"{mod}.jstg.json")
    for key, (args, op_args, res, rhs_binder) in PAIR_NONTAILS.items():
        mod = f"S2b{SHORT[key]}NT"
        d = _gen_pair_nontail_doc(mod, key, args, op_args, res, rhs_binder,
                                  skeleton)
        _write_doc(outdir / f"{mod}.jstg.json", d)
        names.append(f"{mod}.jstg.json")
    for key, (args, op_args, res) in TRIPLE_NONTAILS.items():
        mod = f"S2b{SHORT[key]}NT"
        d = _gen_triple_nontail_doc(mod, key, args, op_args, res, skeleton)
        _write_doc(outdir / f"{mod}.jstg.json", d)
        names.append(f"{mod}.jstg.json")
    for key, (args, op_args) in VOID_NONTAILS.items():
        mod = f"S2b{SHORT[key]}NT"
        d = _gen_void_nontail_doc(mod, key, args, op_args, skeleton)
        _write_doc(outdir / f"{mod}.jstg.json", d)
        names.append(f"{mod}.jstg.json")
    return sorted(names)


# ---------------------------------------------------------------------------
# Coverage-C: keepAlive tail / non-tail docs (coverage-only, never golden).
# ---------------------------------------------------------------------------

def _coverage_skeleton(root: Path) -> dict:
    return json.loads(
        (root / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
         / "fixtures" / "mvar-block-cont" / "BcTake.jstg.json").read_text(
             encoding="utf-8"))


def generate_keepalive_coverage(outdir: Path) -> list[str]:
    """Write the two keepAlive coverage docs (tail + non-tail) under outdir.

    Coverage-only: consumed solely by test_sg37_handler_coverage. Both
    golden corpora (fixtures, generated) are untouched, so the golden
    pins stay byte-exact. Shapes reuse the corpus-B builders.
    """
    root = Path(__file__).resolve().parents[2]
    skeleton = _coverage_skeleton(root)
    names: list[str] = []
    mod = "S2bKeepAliveT"
    d = _gen_base_doc(mod, skeleton)
    op = _gen_op("keepAlive#", ["kept", None, "act"],
                 {"kept": 0, "act": 1}, ["lifted"])
    d["bindings"] = [_gen_entry(mod, [("kept", "lifted"), ("act", "lifted")],
                                op, ["lifted"])]
    _write_doc(outdir / f"{mod}.jstg.json", d)
    names.append(f"{mod}.jstg.json")
    mod = "S2bKeepAliveNT"
    text = json.dumps(skeleton, sort_keys=True, separators=(",", ":"))
    text = text.replace("BcTake", mod)
    text = text.replace("426354616b65", mod.encode().hex())
    d = json.loads(text)
    entry = None
    for b in d["bindings"]:
        for bind in b.get("binds", []):
            if bind["binder"]["id"].get("name") == "entry":
                entry = bind
    assert entry is not None, mod
    base_ord = len(entry["rhs"]["args"])
    ords: dict[str, int] = {}
    for n, (an, ar) in zip(range(base_ord, base_ord + 2),
                           [("kept", "lifted"), ("act", "lifted")]):
        entry["rhs"]["args"].append(
            {"id": {"entity": "binding", "name": an, "ns": "v", "ord": n},
             "reps": [ar]})
        ords[an] = n
    op = _find_op(entry["rhs"], "takeMVar#")
    assert op is not None, mod
    op["op"]["name"] = "keepAlive#"
    op["args"] = [_void_var() if a is None else
                  {"var": {"entity": "binding", "name": a, "ns": "v",
                           "ord": ords[a]}}
                  for a in ["kept", None, "act"]]
    assert op["result_reps"] == ["lifted"], (mod, op["result_reps"])
    _write_doc(outdir / f"{mod}.jstg.json", d)
    names.append(f"{mod}.jstg.json")
    return sorted(names)


# ---------------------------------------------------------------------------
# Coverage-W: weak tail / non-tail docs (coverage-only, never golden).
# ---------------------------------------------------------------------------

# primop -> (closure args, op arg names with None = void#, result reps).
# Shapes mirror real bound205 Hello sites (GHC.Internal.ForeignPtr etc.).
WEAK_TAILS: dict[str, tuple[list, list, list]] = {
    "mkWeak#": ([("k", "lifted"), ("v", "lifted"), ("fin", "lifted")],
                ["k", "v", "fin", None], ["unlifted"]),
    "mkWeakNoFinalizer#": ([("k", "lifted"), ("v", "lifted")],
                           ["k", "v", None], ["unlifted"]),
    "addCFinalizerToWeak#": ([("fp", "addr"), ("ptr", "addr"), ("fl", "int"),
                              ("env", "addr"), ("w", "unlifted")],
                             ["fp", "ptr", "fl", "env", "w", None], ["int"]),
    "deRefWeak#": ([("w", "unlifted")], ["w", None], ["int", "lifted"]),
    "finalizeWeak#": ([("w", "unlifted")], ["w", None], ["int", "lifted"]),
}

WEAK_SHORT = {"mkWeak#": "WeakMk", "mkWeakNoFinalizer#": "WeakMkNo",
              "addCFinalizerToWeak#": "WeakAddC", "deRefWeak#": "WeakDeRef",
              "finalizeWeak#": "WeakFin"}

_TUPLE2_TYCON = {"entity": "tycon", "module": "GHC.Internal.Types",
                 "name": "Tuple2#", "ns": "t", "unit": "ghc-internal"}


def _tuple2_cons() -> dict:
    return {"id": {"entity": "constructor", "module": "GHC.Internal.Types",
                   "name": "(#,#)", "ns": "d", "unit": "ghc-internal"},
            "rep_arity": 2, "tag": 1, "tycon": dict(_TUPLE2_TYCON),
            "unboxed": "tuple"}


def _find_case_by_scrut(e, name: str):
    if isinstance(e, dict):
        if e.get("e") == "case":
            s = e.get("scrut", {})
            if s.get("e") == "op" and s.get("op", {}).get("name") == name:
                return e
        for v in e.values():
            r = _find_case_by_scrut(v, name)
            if r is not None:
                return r
    elif isinstance(e, list):
        for x in e:
            r = _find_case_by_scrut(x, name)
            if r is not None:
                return r
    return None


def generate_weak_coverage(outdir: Path) -> list[str]:
    """Write the ten weak coverage docs (tail + non-tail each) under outdir.

    Coverage-only: consumed solely by test_sg37_handler_coverage. Both
    golden corpora (fixtures, generated) are untouched, so the golden
    pins stay byte-exact. Tail docs are minimal single-closure modules;
    single-result non-tail docs clone the BcTake entry (proven case shape)
    with the scrutinee op swapped plus binder reps; two-result non-tail
    docs are minimal multi-cases over (#,#) (real ForeignPtr shape).
    """
    root = Path(__file__).resolve().parents[2]
    skeleton = _coverage_skeleton(root)
    names: list[str] = []
    for key, (args, op_args, res) in WEAK_TAILS.items():
        mod = f"S2b{WEAK_SHORT[key]}T"
        d = _gen_base_doc(mod, skeleton)
        ords = {n: i for i, (n, _r) in enumerate(args)}
        op = _gen_op(key, op_args, ords, res)
        d["bindings"] = [_gen_entry(mod, args, op, res)]
        _write_doc(outdir / f"{mod}.jstg.json", d)
        names.append(f"{mod}.jstg.json")
    for key, (args, op_args, res) in WEAK_TAILS.items():
        mod = f"S2b{WEAK_SHORT[key]}NT"
        if len(res) == 1:
            text = json.dumps(skeleton, sort_keys=True, separators=(",", ":"))
            text = text.replace("BcTake", mod)
            text = text.replace("426354616b65", mod.encode().hex())
            d = json.loads(text)
            entry = None
            for b in d["bindings"]:
                for bind in b.get("binds", []):
                    if bind["binder"]["id"].get("name") == "entry":
                        entry = bind
            assert entry is not None, mod
            base_ord = len(entry["rhs"]["args"])
            ords = {}
            for n, (an, ar) in zip(range(base_ord, base_ord + len(args)),
                                   args):
                entry["rhs"]["args"].append(
                    {"id": {"entity": "binding", "name": an, "ns": "v",
                            "ord": n},
                     "reps": [ar]})
                ords[an] = n
            op = _find_op(entry["rhs"], "takeMVar#")
            assert op is not None, mod
            op["op"]["name"] = key
            op["args"] = [_void_var() if a is None else
                          {"var": {"entity": "binding", "name": a, "ns": "v",
                                  "ord": ords[a]}}
                          for a in op_args]
            op["result_reps"] = list(res)
            case = _find_case_by_scrut(d, key)
            assert case is not None, mod
            case["binder"]["reps"] = list(res)
            for alt in case.get("alts", []):
                for b in alt.get("binders", []):
                    b["reps"] = list(res)
        else:
            d = _gen_base_doc(mod, skeleton)
            d["constructors"] = [_tuple2_cons()]
            ords = {n: i for i, (n, _r) in enumerate(args)}
            op = _gen_op(key, op_args, ords, res)
            plus = {"args": [{"var": {"entity": "binding", "name": "ipvF",
                                      "ns": "v", "ord": 1}},
                             {"lit": {"l": "number", "type": "int",
                                      "value": "100"}}],
                    "e": "op", "op": {"k": "primop", "name": "+#"},
                    "result_reps": ["int"]}
            body = {"alt_type": {"arity": 2, "t": "multi"},
                    "alts": [{"binders": [
                        {"id": {"entity": "binding", "name": "ipvF",
                               "ns": "v", "ord": 1},
                         "reps": ["int"]},
                        {"id": {"entity": "binding", "name": "ipvV",
                               "ns": "v", "ord": 0},
                         "reps": ["lifted"]}],
                        "con": {"c": "data",
                                "con": {"entity": "constructor",
                                        "module": "GHC.Internal.Types",
                                        "name": "(#,#)", "ns": "d",
                                        "unit": "ghc-internal"}},
                        "rhs": plus}],
                    "binder": {"id": {"entity": "binding", "name": "ds",
                                      "ns": "v", "ord": 1},
                               "reps": list(res)},
                    "e": "case", "scrut": op}
            d["bindings"] = [_gen_entry(mod, args, body, ["int"])]
        _write_doc(outdir / f"{mod}.jstg.json", d)
        names.append(f"{mod}.jstg.json")
    return sorted(names)


# ---------------------------------------------------------------------------
# Coverage-DELAY: delay# tail / non-tail docs (coverage-only, never golden).
# ---------------------------------------------------------------------------

def generate_delay_coverage(outdir: Path) -> list[str]:
    """Write the two delay# coverage docs (tail + non-tail) under outdir.

    Coverage-only: consumed solely by test_sg37_handler_coverage. Both
    golden corpora (fixtures, generated) are untouched, so the golden
    pins stay byte-exact. delay# has no non-void results, so the tail
    doc is a minimal single-closure module with void type reps, and the
    non-tail doc scrutinizes the op under a multi-arity-0 case with one
    binderless default alt (PR-3: zero binders match zero result slots).
    """
    root = Path(__file__).resolve().parents[2]
    skeleton = _coverage_skeleton(root)
    names: list[str] = []
    mod = "S2bDelayT"
    d = _gen_base_doc(mod, skeleton)
    op = _gen_op("delay#", ["us", None], {"us": 0}, [])
    d["bindings"] = [_gen_entry(mod, [("us", "int")], op, [])]
    _write_doc(outdir / f"{mod}.jstg.json", d)
    names.append(f"{mod}.jstg.json")
    mod = "S2bDelayNT"
    d = _gen_base_doc(mod, skeleton)
    op = {"args": [{"var": {"entity": "binding", "name": "us", "ns": "v",
                            "ord": 0}},
                   _void_var()],
          "e": "op", "op": {"k": "primop", "name": "delay#"},
          "result_reps": []}
    plus = {"args": [{"var": {"entity": "binding", "name": "n", "ns": "v",
                              "ord": 1}},
                     {"lit": {"l": "number", "type": "int", "value": "100"}}],
            "e": "op", "op": {"k": "primop", "name": "+#"},
            "result_reps": ["int"]}
    body = {"alt_type": {"arity": 0, "t": "multi"},
            "alts": [{"binders": [], "con": {"c": "default"}, "rhs": plus}],
            "binder": {"id": {"entity": "binding", "name": "ds", "ns": "v",
                              "ord": 0},
                       "reps": []},
            "e": "case", "scrut": op}
    d["bindings"] = [_gen_entry(mod, [("us", "int"), ("n", "int")],
                                body, ["int"])]
    _write_doc(outdir / f"{mod}.jstg.json", d)
    names.append(f"{mod}.jstg.json")
    return sorted(names)


# ---------------------------------------------------------------------------
# Coverage-wait: waitRead#/waitWrite# tail / non-tail docs (coverage-only).
# ---------------------------------------------------------------------------

def generate_wait_coverage(outdir: Path) -> list[str]:
    """Write the four wait coverage docs (tail + non-tail each) under outdir.

    Coverage-only: consumed solely by test_sg37_handler_coverage. Both
    golden corpora (fixtures, generated) are untouched, so the golden
    pins stay byte-exact. waitRead#/waitWrite# have the delay# shape
    ((Int#, State#) -> State#, no non-void results), so both builders
    mirror generate_delay_coverage exactly (minimal void tail module;
    non-tail scrutinizes the op under a multi-arity-0 case with one
    binderless default alt).
    """
    root = Path(__file__).resolve().parents[2]
    skeleton = _coverage_skeleton(root)
    names: list[str] = []
    for opname, tag in (("waitRead#", "WaitRead"), ("waitWrite#", "WaitWrite")):
        mod = f"S2b{tag}T"
        d = _gen_base_doc(mod, skeleton)
        op = _gen_op(opname, ["fd", None], {"fd": 0}, [])
        d["bindings"] = [_gen_entry(mod, [("fd", "int")], op, [])]
        _write_doc(outdir / f"{mod}.jstg.json", d)
        names.append(f"{mod}.jstg.json")
        mod = f"S2b{tag}NT"
        d = _gen_base_doc(mod, skeleton)
        op = {"args": [{"var": {"entity": "binding", "name": "fd", "ns": "v",
                                "ord": 0}},
                       _void_var()],
              "e": "op", "op": {"k": "primop", "name": opname},
              "result_reps": []}
        plus = {"args": [{"var": {"entity": "binding", "name": "n", "ns": "v",
                                  "ord": 1}},
                         {"lit": {"l": "number", "type": "int", "value": "100"}}],
                "e": "op", "op": {"k": "primop", "name": "+#"},
                "result_reps": ["int"]}
        body = {"alt_type": {"arity": 0, "t": "multi"},
                "alts": [{"binders": [], "con": {"c": "default"}, "rhs": plus}],
                "binder": {"id": {"entity": "binding", "name": "ds", "ns": "v",
                                  "ord": 0},
                           "reps": []},
                "e": "case", "scrut": op}
        d["bindings"] = [_gen_entry(mod, [("fd", "int"), ("n", "int")],
                                    body, ["int"])]
        _write_doc(outdir / f"{mod}.jstg.json", d)
        names.append(f"{mod}.jstg.json")
    return sorted(names)


# ---------------------------------------------------------------------------
# Coverage-nand: fetchNand tail / non-tail docs (coverage-only).
# ---------------------------------------------------------------------------

def generate_nand_coverage(outdir: Path) -> list[str]:
    """Write the four NAND coverage docs (tail + non-tail each) under outdir.

    Coverage-only: consumed solely by test_sg37_handler_coverage. Both
    golden corpora (fixtures, generated) are untouched, so the golden
    pins stay byte-exact. Unlike delay#/wait#, the NAND ops return one
    word/int lane, so the non-tail doc binds the result (PR-3: one
    binder matches one result slot) and returns it (identity rhs).
    Arg/rep shapes mirror the D5 contract: addr (3,2) over
    (addr, word, void#), array (4,2) over (unlifted, int, int,
    void#); result_reps carry only the physical lane (VOID elided
    per the normalized Reader form).
    """
    root = Path(__file__).resolve().parents[2]
    skeleton = _coverage_skeleton(root)
    solo_con = next(c for c in skeleton["constructors"] if c["id"]["name"] == "MkSolo#")
    solo_ty = next(t for t in skeleton["tycons"] if t["id"]["name"] == "Solo#")
    names: list[str] = []
    specs = (("fetchNandWordAddr#", "NandAddr", [("base", "addr"), ("operand", "word")],
              ["base", "operand", None], "word"),
             ("fetchNandIntArray#", "NandArray",
              [("arr", "unlifted"), ("idx", "int"), ("operand", "int")],
              ["arr", "idx", "operand", None], "int"))
    for opname, tag, entry_args, op_args, res in specs:
        # V3.4: binder ordinals are per-name pre-order from 0 (each
        # distinct name starts at 0); uses match their binder.
        ords = {n: 0 for n, _r in entry_args}
        mod = f"S2b{tag}T"
        d = _gen_base_doc(mod, skeleton)
        op = _gen_op(opname, op_args, ords, [res])
        d["bindings"] = [_gen_entry(mod, entry_args, op, [res])]
        for i, arg in enumerate(
                d["bindings"][0]["binds"][0]["rhs"]["args"]):
            arg["id"]["ord"] = 0
        _write_doc(outdir / f"{mod}.jstg.json", d)
        names.append(f"{mod}.jstg.json")
        mod = f"S2b{tag}NT"
        d = _gen_base_doc(mod, skeleton)
        d["constructors"] = [dict(solo_con)]
        d["tycons"] = [dict(solo_ty)]
        op = _gen_op(opname, op_args, ords, [res])
        wident = {"entity": "binding", "name": "w", "ns": "v", "ord": 0}
        body = {"alt_type": {"arity": 1, "t": "multi"},
                "alts": [{"binders": [{"id": wident, "reps": [res]}],
                          "con": {"c": "data",
                                  "con": {"entity": "constructor",
                                          "module": "GHC.Internal.Types",
                                          "name": "MkSolo#", "ns": "d",
                                          "unit": "ghc-internal"}},
                          "rhs": {"e": "app", "fun": wident, "args": []}}],
                "binder": {"id": {"entity": "binding", "name": "ds", "ns": "v",
                                  "ord": 0},
                           "reps": []},
                "e": "case", "scrut": op}
        d["bindings"] = [_gen_entry(mod, entry_args, body, [res])]
        for arg in d["bindings"][0]["binds"][0]["rhs"]["args"]:
            arg["id"]["ord"] = 0
        _write_doc(outdir / f"{mod}.jstg.json", d)
        names.append(f"{mod}.jstg.json")
    return sorted(names)


# ---------------------------------------------------------------------------
# Coverage-concurrency: yield# tail / non-tail docs (coverage-only, never golden).
# ---------------------------------------------------------------------------

def generate_concurrency_coverage(outdir: Path) -> list[str]:
    """Write the two yield# coverage docs (tail + non-tail) under outdir.

    Coverage-only: consumed solely by test_sg37_handler_coverage. Both
    golden corpora (fixtures, generated) are untouched, so the golden
    pins stay byte-exact. yield# has no non-void lanes (1 void arg, 1
    void result), so the tail doc is a minimal single-closure module
    with void type reps, and the non-tail doc scrutinizes the op under
    a multi-arity-0 case with one binderless default alt (PR-3: zero
    binders match zero result slots). Mirrors generate_delay_coverage.
    """
    root = Path(__file__).resolve().parents[2]
    skeleton = _coverage_skeleton(root)
    names: list[str] = []
    mod = "S2bYieldT"
    d = _gen_base_doc(mod, skeleton)
    # yield# takes exactly one (void State#) actual, unlike delay#'s two.
    # The entry keeps one dummy int param: zero-param top-level closures
    # are refused as function values/CAFs.
    op = _gen_op("yield#", [None], {}, [])
    d["bindings"] = [_gen_entry(mod, [("us", "int")], op, [])]
    _write_doc(outdir / f"{mod}.jstg.json", d)
    names.append(f"{mod}.jstg.json")
    mod = "S2bYieldNT"
    d = _gen_base_doc(mod, skeleton)
    op = {"args": [_void_var()],
          "e": "op", "op": {"k": "primop", "name": "yield#"},
          "result_reps": []}
    plus = {"args": [{"var": {"entity": "binding", "name": "n", "ns": "v",
                              "ord": 0}},
                     {"lit": {"l": "number", "type": "int", "value": "100"}}],
            "e": "op", "op": {"k": "primop", "name": "+#"},
            "result_reps": ["int"]}
    body = {"alt_type": {"arity": 0, "t": "multi"},
            "alts": [{"binders": [], "con": {"c": "default"}, "rhs": plus}],
            "binder": {"id": {"entity": "binding", "name": "ds", "ns": "v",
                              "ord": 0},
                       "reps": []},
            "e": "case", "scrut": op}
    d["bindings"] = [_gen_entry(mod, [("n", "int")],
                                body, ["int"])]
    _write_doc(outdir / f"{mod}.jstg.json", d)
    names.append(f"{mod}.jstg.json")
    return sorted(names)


# ---------------------------------------------------------------------------
# Coverage-CCS: clearCCS tail / non-tail docs (coverage-only, never golden).
# ---------------------------------------------------------------------------

def generate_ccs_coverage(outdir: Path) -> list[str]:
    """Write the two clearCCS coverage docs (tail + non-tail) under outdir.

    Coverage-only: consumed solely by test_sg37_handler_coverage. Both
    golden corpora (fixtures, generated) are untouched, so the golden
    pins stay byte-exact. Mirrors the keepAlive pair (control-effect
    handler, lifted action): tail doc is minimal single-closure;
    non-tail clones the BcTake entry with the scrutinee op swapped.
    """
    root = Path(__file__).resolve().parents[2]
    skeleton = _coverage_skeleton(root)
    names: list[str] = []
    mod = "S2bCcsClearT"
    d = _gen_base_doc(mod, skeleton)
    op = _gen_op("clearCCS#", ["act", None], {"act": 0}, ["lifted"])
    d["bindings"] = [_gen_entry(mod, [("act", "lifted")], op, ["lifted"])]
    _write_doc(outdir / f"{mod}.jstg.json", d)
    names.append(f"{mod}.jstg.json")
    mod = "S2bCcsClearNT"
    text = json.dumps(skeleton, sort_keys=True, separators=(",", ":"))
    text = text.replace("BcTake", mod)
    text = text.replace("426354616b65", mod.encode().hex())
    d = json.loads(text)
    entry = None
    for b in d["bindings"]:
        for bind in b.get("binds", []):
            if bind["binder"]["id"].get("name") == "entry":
                entry = bind
    assert entry is not None, mod
    base_ord = len(entry["rhs"]["args"])
    ords: dict[str, int] = {}
    for n, (an, ar) in zip(range(base_ord, base_ord + 1),
                           [("act", "lifted")]):
        entry["rhs"]["args"].append(
            {"id": {"entity": "binding", "name": an, "ns": "v", "ord": n},
             "reps": [ar]})
        ords[an] = n
    op = _find_op(entry["rhs"], "takeMVar#")
    assert op is not None, mod
    op["op"]["name"] = "clearCCS#"
    op["args"] = [_void_var() if a is None else
                  {"var": {"entity": "binding", "name": a, "ns": "v",
                           "ord": ords[a]}}
                  for a in ["act", None]]
    assert op["result_reps"] == ["lifted"], (mod, op["result_reps"])
    _write_doc(outdir / f"{mod}.jstg.json", d)
    names.append(f"{mod}.jstg.json")
    return sorted(names)


# ---------------------------------------------------------------------------
# Live probe (in-package: Main.compile + Primops + registries).
# ---------------------------------------------------------------------------

PROBE = r"""
package ghcjvm.compiler;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
public class SpecGenS2bProbe {
  static String hex(byte[] b) {
    StringBuilder sb = new StringBuilder(b.length * 2);
    for (byte x : b) {
      sb.append(Character.forDigit((x >> 4) & 0xF, 16));
      sb.append(Character.forDigit(x & 0xF, 16));
    }
    return sb.toString();
  }
  static String sha(byte[] b) throws Exception {
    return hex(MessageDigest.getInstance("SHA-256").digest(b));
  }
  public static void main(String[] args) throws Exception {
    switch (args[0]) {
      case "emitters" -> emitters();
      case "compile" -> compile(Path.of(args[1]));
      case "registry" -> registry(Arrays.copyOfRange(args, 1, args.length));
      default -> throw new IllegalArgumentException(args[0]);
    }
  }
  static void emitters() throws Exception {
    for (String n : Primops.names()) {
      if (n.startsWith("__test_")) {
        continue;
      }
      Primops.Spec s = Primops.spec(n);
      int na = s.argSlots();
      int nr = s.resultSlots();
      // TT1-2/TT2-1: non-identity slot arrays. Identity slots (a[0] == 0)
      // made hardcoded-slot mutants (e.g. cb.aload(0) for cb.aload(a[0]))
      // emit byte-identical classes, invisible to this golden.
      final int SLOT_BASE = 5;
      int[] a = new int[na];
      for (int i = 0; i < na; i++) {
        a[i] = SLOT_BASE + i;
      }
      int[] r = new int[nr];
      for (int i = 0; i < nr; i++) {
        r[i] = SLOT_BASE + na + i;
      }
      String payload;
      try {
        String cls = "E" + n.replaceAll("[^A-Za-z0-9]", "_");
        byte[] bytes = java.lang.classfile.ClassFile.of().build(
            java.lang.constant.ClassDesc.of(cls),
            cb -> cb.withMethod("run",
                java.lang.constant.MethodTypeDesc.of(
                    java.lang.constant.ConstantDescs.CD_void),
                9,
                mb -> mb.withCode(mcb -> {
                  s.emitter().emit(mcb, a, r);
                  mcb.return_();
                })));
        payload = sha(bytes);
      } catch (IllegalStateException e) {
        payload = "REFUSING:" + e.getMessage();
      }
      System.out.println("EMIT " + n + "\t" + payload);
    }
  }
  static final class SinkCapExceeded extends RuntimeException {
    SinkCapExceeded(String m) { super(m); }
  }
  static String sanitizeSink(String s) {
    return s.replaceAll("[^A-Za-z0-9._-]", "_");
  }
  static long parseSinkLong(String v, String name) {
    try {
      long l = Long.parseLong(v.trim());
      if (l <= 0) throw new SinkCapExceeded("raw sink: " + name + " must be > 0");
      return l;
    } catch (NumberFormatException e) {
      throw new SinkCapExceeded("raw sink: bad " + name + ": " + v);
    }
  }
  static void compile(Path dir) throws Exception {
    List<Path> docs = new ArrayList<>();
    try (var st = Files.walk(dir)) {
      st.filter(p -> Files.isRegularFile(p)
          && p.getFileName().toString().endsWith(".jstg.json"))
          .sorted().forEach(docs::add);
    }
    // Bounded OPT-IN raw-manifest sink (default OFF). Enabled by
    // S2B_RAW_SINK_DIR (explicit out-dir). When on, each ENTRY's raw bytes
    // are written to the out-dir for the later leased capture/proof window.
    // Bounded by S2B_RAW_SINK_MAX_FILES (default 2000) and
    // S2B_RAW_SINK_MAX_BYTES (default 67108864); exceeding either fails
    // loud (aborts the probe, non-zero exit), never silent truncation.
    String sinkDir = System.getenv("S2B_RAW_SINK_DIR");
    Path sink = null;
    long sinkMaxFiles = 2000;
    long sinkMaxBytes = 67108864L;
    if (sinkDir != null && !sinkDir.isEmpty()) {
      sink = Path.of(sinkDir);
      Files.createDirectories(sink);
      String mf = System.getenv("S2B_RAW_SINK_MAX_FILES");
      if (mf != null && !mf.isEmpty()) sinkMaxFiles = parseSinkLong(mf, "MAX_FILES");
      String mb = System.getenv("S2B_RAW_SINK_MAX_BYTES");
      if (mb != null && !mb.isEmpty()) sinkMaxBytes = parseSinkLong(mb, "MAX_BYTES");
    }
    long sinkFiles = 0;
    long sinkBytes = 0;
    for (Path doc : docs) {
      String file = dir.relativize(doc).toString();
      try {
        Map<String, byte[]> entries = Main.compile(List.of(doc));
        for (var e : new TreeMap<>(entries).entrySet()) {
          System.out.println("ENTRY " + file + "\t" + e.getKey() + "\t" + sha(e.getValue()));
          if (sink != null) {
            byte[] raw = e.getValue();
            if (sinkFiles >= sinkMaxFiles) {
              throw new SinkCapExceeded("raw sink: file cap exceeded (" + sinkMaxFiles + ")");
            }
            if (sinkBytes + raw.length > sinkMaxBytes) {
              throw new SinkCapExceeded("raw sink: byte cap exceeded (" + sinkMaxBytes + ")");
            }
            String name = sanitizeSink(file) + "__" + sanitizeSink(e.getKey());
            Path out = sink.resolve(name);
            if (!out.normalize().startsWith(sink.normalize())) {
              throw new SinkCapExceeded("raw sink: path escape: " + name);
            }
            try {
              Files.write(out, raw);
            } catch (java.io.IOException ioe) {
              throw new SinkCapExceeded("raw sink: write failed: " + ioe.getMessage());
            }
            sinkFiles++;
            sinkBytes += raw.length;
          }
        }
      } catch (SinkCapExceeded sce) {
        throw sce;
      } catch (Throwable t) {
        String msg = (t.getClass().getName() + ": " + t.getMessage())
            .replace("\t", " ").replace("\n", " ").replace("\r", " ");
        System.out.println("FAIL " + file + "\t" + msg);
      }
    }
  }
  static void registry(String[] classes) throws Exception {
    for (String cls : classes) {
      var f = (PrimopFamilySpi) Class.forName("ghcjvm.compiler." + cls)
          .getDeclaredConstructor().newInstance();
      System.out.println("FAM " + f.id());
      for (String h : new java.util.TreeSet<>(f.handlers().keySet())) {
        System.out.println("HANDLER " + h);
      }
    }
  }
}
"""

# Bounded OPT-IN raw-manifest sink (default OFF; test-only, for the later
# leased capture/proof window). The probe's compile mode discards entry bytes
# after hashing (prints only ENTRY/sha). When S2B_RAW_SINK_DIR is set to an
# explicit out-dir, the probe also writes each ENTRY's raw bytes there.
# Bounds (fail loud past cap, aborting the probe): S2B_RAW_SINK_MAX_FILES
# (default 2000), S2B_RAW_SINK_MAX_BYTES (default 67108864 = 64MiB).
RAW_SINK_DIR_ENV = "S2B_RAW_SINK_DIR"
RAW_SINK_MAX_FILES_ENV = "S2B_RAW_SINK_MAX_FILES"
RAW_SINK_MAX_BYTES_ENV = "S2B_RAW_SINK_MAX_BYTES"
RAW_SINK_DEFAULT_MAX_FILES = 2000
RAW_SINK_DEFAULT_MAX_BYTES = 67108864

COVERAGE_LOG = r"""
package ghcjvm.compiler;
public final class S2bCoverageLog {
  private S2bCoverageLog() {}
  public static void log(String name, boolean tail) {
    System.out.println("HIT " + name + "\t" + (tail ? "tail" : "nontail"));
  }
}
"""

# The dispatch call the SG3-7 arm instruments (fails loudly on rot).
COVERAGE_ANCHOR = "      h.lower(op, k, m, ctx);\n"


def javac() -> str:
    home = os.environ.get("JAVA_HOME")
    if home:
        return str(Path(home) / "bin" / "javac")
    return "javac"


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    if home:
        return str(Path(home) / "bin" / "java")
    return "java"


def build_probe(compiler_src: Path, rts_src: Path, extra: dict[str, str],
                tag: str) -> Path:
    """Compile the probe against a source tree; return the classes dir.

    ``extra`` maps compiler-package filenames to additional sources
    (coverage logger). The classes dir lives under /tmp.
    """
    td = Path(tempfile.mkdtemp(prefix=f"specgen-s2b-{tag}-", dir="/tmp"))
    (td / "SpecGenS2bProbe.java").write_text(PROBE, encoding="utf-8")
    units = [td / "SpecGenS2bProbe.java"]
    for name, text in extra.items():
        p = td / name
        p.write_text(text, encoding="utf-8")
        units.append(p)
    out = td / "out"
    out.mkdir()
    compiled = subprocess.run(
        [javac(), "--release", "25", "-d", str(out), "--source-path",
         str(compiler_src) + os.pathsep + str(rts_src) + os.pathsep + str(td),
         *[str(u) for u in units]],
        capture_output=True, text=True, timeout=300,
    )
    if compiled.returncode != 0:
        raise AssertionError(
            "probe javac failed:\n" + compiled.stdout + compiled.stderr)
    return out


def copy_tree(compiler_src: Path, rts_src: Path, tag: str) -> tuple[Path, Path]:
    """Copy the compiler+RTS trees to /tmp for patching; return src roots."""
    td = Path(tempfile.mkdtemp(prefix=f"specgen-s2b-{tag}-tree-", dir="/tmp"))
    comp = td / "compiler"
    rts = td / "rts"
    shutil.copytree(compiler_src, comp)
    shutil.copytree(rts_src, rts)
    return comp, rts


def run_probe(classes: Path, *args: str, timeout: int = 300) -> str:
    proc = subprocess.run(
        [java(), "-cp", str(classes), "ghcjvm.compiler.SpecGenS2bProbe", *args],
        capture_output=True, text=True, timeout=timeout,
    )
    if proc.returncode != 0:
        raise AssertionError("probe run failed:\n" + proc.stdout + proc.stderr)
    return proc.stdout


_HEX64 = frozenset("0123456789abcdef")


def _check_sha(what: str, sha: str) -> None:
    if len(sha) != 64 or any(c not in _HEX64 for c in sha):
        raise AssertionError(f"probe: bad sha for {what}: {sha!r}")


def parse_emitters(text: str) -> dict[str, str]:
    out: dict[str, str] = {}
    for line in text.splitlines():
        if not line.startswith("EMIT "):
            if line.strip():
                raise AssertionError(f"probe: unexpected line: {line!r}")
            continue
        rest = line[len("EMIT "):]
        name, _, payload = rest.partition("\t")
        if not name or not payload or name in out:
            raise AssertionError(f"probe: bad/duplicate EMIT: {line!r}")
        if not payload.startswith("REFUSING:"):
            _check_sha(name, payload)
        out[name] = payload
    return out


def parse_compiles(text: str) -> dict[str, dict]:
    """file -> {"entries": {name: sha}} or {"fail": msg}."""
    out: dict[str, dict] = {}
    for line in text.splitlines():
        if line.startswith("ENTRY "):
            rest = line[len("ENTRY "):]
            file, _, tail = rest.partition("\t")
            entry, _, sha = tail.partition("\t")
            if not file or not entry or not sha:
                raise AssertionError(f"probe: bad ENTRY: {line!r}")
            _check_sha(f"{file}/{entry}", sha)
            cur = out.setdefault(file, {"entries": {}})
            if "fail" in cur or entry in cur["entries"]:
                raise AssertionError(f"probe: duplicate ENTRY: {line!r}")
            cur["entries"][entry] = sha
        elif line.startswith("FAIL "):
            rest = line[len("FAIL "):]
            file, _, msg = rest.partition("\t")
            if not file or not msg or file in out:
                raise AssertionError(f"probe: bad/duplicate FAIL: {line!r}")
            out[file] = {"fail": msg}
        elif line.startswith("HIT "):
            continue  # coverage runs share the compile mode; parsed separately
        elif line.strip():
            raise AssertionError(f"probe: unexpected line: {line!r}")
    return out


def parse_registry(text: str) -> tuple[set[str], set[str]]:
    fams: set[str] = set()
    handlers: set[str] = set()
    for line in text.splitlines():
        if line.startswith("FAM "):
            fam = line[len("FAM "):]
            if not fam or fam in fams:
                raise AssertionError(f"probe: bad/duplicate FAM: {line!r}")
            fams.add(fam)
        elif line.startswith("HANDLER "):
            name = line[len("HANDLER "):]
            if not name or "\t" in name or " " in name:
                raise AssertionError(f"probe: bad HANDLER: {line!r}")
            handlers.add(name)
        elif line.strip():
            raise AssertionError(f"probe: unexpected line: {line!r}")
    return fams, handlers


def parse_hits(text: str) -> set[tuple[str, str]]:
    hits: set[tuple[str, str]] = set()
    for line in text.splitlines():
        if line.startswith("HIT "):
            rest = line[len("HIT "):]
            name, _, pos = rest.partition("\t")
            if not name or pos not in ("tail", "nontail"):
                raise AssertionError(f"probe: bad HIT: {line!r}")
            hits.add((name, pos))
    return hits


def live_registry_keys(classes: Path) -> set[str]:
    """Handler keys from the live registries; family ids cross-checked."""
    fams = spec_gen.load_families(FAMILIES)
    out = run_probe(classes, "registry",
                    *[str(f["java_class"]) for f in sorted(
                        fams, key=lambda x: str(x["family"]))])
    fam_ids, handlers = parse_registry(out)
    want = {str(f["family"]) for f in fams}
    if fam_ids != want:
        raise AssertionError(
            f"registry families {sorted(fam_ids)} != JSON {sorted(want)}")
    return handlers


# ---------------------------------------------------------------------------
# Comparisons (raise with diff detail; mutants wrap in assertRaises).
# ---------------------------------------------------------------------------

def check_emitters(golden: dict[str, str], live: dict[str, str]) -> None:
    only_golden = sorted(set(golden) - set(live))
    only_live = sorted(set(live) - set(golden))
    changed = sorted(n for n in set(golden) & set(live) if golden[n] != live[n])
    if only_golden or only_live or changed:
        raise AssertionError(
            "emitters differ: only-golden=%s only-live=%s changed=%s"
            % (only_golden[:5], only_live[:5], changed[:5]))


def check_compiles(golden: dict[str, dict], live: dict[str, dict]) -> None:
    only_golden = sorted(set(golden) - set(live))
    only_live = sorted(set(live) - set(golden))
    changed: list[str] = []
    for name in sorted(set(golden) & set(live)):
        if golden[name] != live[name]:
            changed.append(name)
    if only_golden or only_live or changed:
        raise AssertionError(
            "compiles differ: only-golden=%s only-live=%s changed=%s"
            % (only_golden[:5], only_live[:5], changed[:5]))


def check_coverage(keys: set[str], hits: set[tuple[str, str]]) -> None:
    missing = sorted(f"{k}/{p}" for k in keys for p in ("tail", "nontail")
                     if (k, p) not in hits)
    if missing:
        raise AssertionError(f"SG3-7 coverage missing: {missing}")


def instrumented_classes() -> tuple[Path, Path]:
    """Test-only instrumented build: dispatch logs (name, position).

    Copies the live trees, applies the one-line logging patch at the
    handler call site (failing loudly when the anchor is not unique),
    and builds the probe against the copy. Returns (classes, tree) so
    callers can clean the tree.
    """
    comp, rts = copy_tree(SRC_ROOT, RTS_ROOT, "cov")
    codegen = comp / "ghcjvm" / "compiler" / "Codegen.java"
    text = codegen.read_text(encoding="utf-8")
    if text.count(COVERAGE_ANCHOR) != 1:
        raise AssertionError(
            "coverage anchor not unique: dispatch shape changed?")
    patched = text.replace(
        COVERAGE_ANCHOR,
        "      S2bCoverageLog.log(op.op().name(), k instanceof Tail);\n"
        + COVERAGE_ANCHOR, 1)
    codegen.write_text(patched, encoding="utf-8")
    classes = build_probe(comp, rts, {"S2bCoverageLog.java": COVERAGE_LOG},
                          "cov")
    return classes, comp.parent


class SpecGenS2bTests(unittest.TestCase):
    maxDiff = 4096

    @classmethod
    def setUpClass(cls) -> None:
        if not GOLDEN.is_file():
            raise AssertionError(f"missing golden {GOLDEN}")
        cls.golden = json.loads(GOLDEN.read_text(encoding="utf-8"))
        cls.classes = build_probe(SRC_ROOT, RTS_ROOT, {}, "golden")
        cls.corpus_dir = Path(tempfile.mkdtemp(prefix="specgen-s2b-corpus-",
                                               dir="/tmp"))
        cls.generated = generate_corpus(ROOT, cls.corpus_dir)
        cls.live_emitters = parse_emitters(run_probe(cls.classes, "emitters"))
        cls.live_fixtures = parse_compiles(
            run_probe(cls.classes, "compile", str(FIXTURES)))
        cls.live_generated = parse_compiles(
            run_probe(cls.classes, "compile", str(cls.corpus_dir)))
        cls.registry_keys = live_registry_keys(cls.classes)
        cls.cov_classes, cls.cov_tree = instrumented_classes()

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.corpus_dir, ignore_errors=True)
        shutil.rmtree(cls.cov_tree, ignore_errors=True)

    def test_inputs_nonvacuous(self) -> None:
        self.assertTrue(self.golden["emitters"], "golden emitters empty")
        self.assertTrue(self.golden["fixtures"], "golden fixtures empty")
        self.assertTrue(self.golden["generated"], "golden generated empty")
        self.assertTrue(self.registry_keys, "live registry keys empty")
        self.assertEqual(self.generated, EXPECTED_GENERATED)

    def test_emitters_match_golden(self) -> None:
        # Additive scope (move-only golden: s2b_golden.json keeps its 394
        # rows byte-exact): live must equal the old names plus exactly the
        # registered post-freeze names (five prior + three Goal-0024 carry
        # names, evidenced by WordArithmeticCheck emit/verify/run, + four
        # Goal-0024 float-conversions names, evidenced by
        # FloatingConversionsCheck, + two Goal-0024 pdep/pext names,
        # evidenced by PdepPextCheck, + five Goal-0024 weak names (mkWeak#,
        # mkWeakNoFinalizer#, addCFinalizerToWeak#, deRefWeak#, finalizeWeak#),
        # evidenced by test_weak_emitrun.py tail/non-tail compile/link/run
        # below the registry trigger, + 36 already-accepted S1/S2 and
        # bitReverse8/16/32 names per Root accounting 2026-10-13, each
        # carrying retained native/JVM evidence: 8 FMA via
        # FloatingPointOpsCheck + FloatingNegativeFmaCheck, 3 Int
        # carry/wide via IntegerArithmeticCheck + IntegerWideCheck,
        # 6 sized quotRem 8/16/32 via IntegerArithmeticCheck +
        # IntegerWideCheck, 19 Word bits via WordBitOpsCheck +
        # WordBitNarrowCheck + WordBitReverseCheck, 7 Word64 lanes via
        # Word64BitOpsCheck, getCurrentCCS# via CcsCheck, + 6 narrow
        # pdep/pext names via NarrowPdepPextCheck, + quotRemWord2# via
        # WordQuotRem2Check, + five Goal-0024 ADDR-ORD names (ltAddr#,
        # leAddr#, gtAddr#, geAddr#, neAddr#) via AddrCmpCheck direct
        # emit/verify/run + spec/admission gate, + seven Goal-0024
        # ARRAY-SIZE/COPY names (sizeofArray#, sizeofMutableArray#,
        # sizeofSmallArray#, sizeofSmallMutableArray#,
        # getSizeofSmallMutableArray#, copyArray#, copySmallArray#) via
        # ArraySizeCheck direct emit/verify/run + spec/admission gate, +
        # two Goal-0024 ADDR-ARITH names (minusAddr#, remAddr#) via
        # AddrArithCheck direct emit/verify/run + spec/admission gate, +
        # two Goal-0024 WIDE-MUL names (timesWord2#, mulIntMayOflo#) via
        # WideMulCheck direct emit/verify/run + spec/admission gate, + one
        # Goal-0024 SHRINK name (shrinkSmallMutableArray#) via ArraySizeCheck
        # direct emit/verify/run + spec/admission gate, + three Goal-0024
        # ATOMIC names (atomicSwapMutVar#, atomicModifyMutVar2#,
        # atomicModifyMutVar_#) via MutVarAtomicEmitCheck direct emit/verify/
        # run + spec/admission gate, + eighteen Goal-0024 OFFADDR names
        # (readInt8OffAddr#, writeInt8OffAddr#, readCharOffAddr#,
        # writeCharOffAddr#, readWord8OffAddrAsChar#,
        # writeWord8OffAddrAsChar#, readInt32OffAddr#,
        # readWord32OffAddr#, writeInt32OffAddr#, writeWord32OffAddr#,
        # readFloatOffAddr#, writeFloatOffAddr#, indexInt8OffAddr#,
        # indexWord8OffAddr#, indexWord8OffAddrAsChar#,
        # indexInt32OffAddr#, indexWord32OffAddr#, indexFloatOffAddr#)
        # via OffAddrCheck direct emit/verify/run + spec/admission gate, +
        # sixteen Goal-0024 PREFETCH names (prefetchByteArray0-3#,
        # prefetchMutableByteArray0-3#, prefetchAddr0-3#,
        # prefetchValue0-3#) via PrefetchCheck direct emit/verify/run +
        # spec/admission gate, + three Goal-0024 RAISE names
        # (raiseUnderflow#, raiseOverflow#, raiseDivZero#) via
        # RaiseCheck direct emit/verify + spec/admission gate, + three
        # Goal-0024 FPDECODE names (decodeDouble_2Int#, decodeDouble_Int64#,
        # decodeFloat_Int#) via FpDecodeCheck direct emit/verify/run (278
        # probe runs: 59 edges x sep/alias/degenerate) + spec gate, + two
        # Goal-0024 CCS names (getCCSOf#, clearCCS#) via CcsOfCheck (13
        # family + 24 registered) + CcsClearCheck (23 family + 18
        # registered) direct emit/verify/run + spec/control gate, + six
        # Goal-0024 ARRAYVIEW names (cloneArray#, cloneSmallArray#,
        # thawArray#, thawSmallArray#, unsafeThawArray#,
        # unsafeThawSmallArray#) via ArrayViewCheck direct emit/verify/run
        # (32 family + 32 registered) + spec gate, + one Goal-0024 BULK
        # name (setAddrRange#) via BulkFillCheck direct emit/verify/run
        # (28 family + 9 registered) + spec gate, + one Goal-0024 DELAY
        # name (delay#; refusing handler-owned emitter, MVar precedent)
        # via DelayEmitCheck direct emit/verify/run (31 family + 12
        # registered, RC-2 order pinned) + spec gate, + ten Goal-0024
        # BYTEARRAYATOMIC names via ByteArrayAtomicEmitCheck direct
        # emit/verify/run (family classfile + runtime heap/pinned
        # witnesses + 10 registered) + spec gate, + three Goal-0024
        # STABLEPTR names via StablePtrCheck direct emit/verify/run
        # (14 runtime + 25 family + 6 registered, poly flags pinned)
        # + spec gate, + thirty Goal-0024 OFFADDR64 names via
        # OffAddr64Check direct emit/verify/run (198 family +
        # 30 registered) + spec gate, + thirteen Goal-0024
        # OFFADDR32BYTE names via OffAddr32ByteCheck direct
        # emit/verify/run (155 family + 13 registered) + spec gate, +
        # twelve Goal-0024 OFFADDR16 names via OffAddr16Check direct
        # emit/verify/run (90 family + registered/Admission) + spec
        # gate, + one Goal-0024 CONCURRENCY name (yield#) via
        # ConcurrencyCheck direct emit/verify/run (29 family + 12
        # registered) + spec gate, + nine Goal-0024 OFFADDRATOMIC
        # names via OffAddrAtomicCheck direct emit/verify/run (239
        # family + 9 registered) + spec gate, + five Goal-0024 W5
        # names via AddrCopyCheck (95) + ByteArrayAddrCopyCheck (126)
        # direct emit/verify/run + spec gate, + three Goal-0024
        # ETCTRACE names via EtcTraceCheck (47) direct emit/verify/run
        # + spec gate, + thirty-four Goal-0024 W1 NATIVEMATH names
        # via NativeMathCheck (27) direct emit/verify/run +
        # NativeMathHaskellCheck 366-row compiled-Haskell/native
        # differential + spec gate, + four Goal-0024 MINMAX names
        # via MinMaxCheck (92) direct emit/verify/run + spec gate,
        # + one Goal-0024 F-A2 name via AddrPointerCheck (93) runtime
        # bridge checks + AP fixtures + spec gate, + seven Goal-0024
        # L2a names via OffAddrPointerCheck (88) + EmitCheck (246)
        # + fixtures + spec gate, + six Goal-0024 L2b names via
        # ByteArrayPointerCheck (127) + EmitCheck (76+123+14)
        # + fixtures + spec gate, + two Goal-0024 F-CAS32/64 names
        # via NarrowAddrCasCheck (32) + FamilyCheck (18) + Haskell
        # fixtures + spec gate, + twelve Goal-0024 STABLEPTRCELL names
        # via StablePtrCellCheck (343) + StablePtrCellEmitCheck (141)
        # + fixtures + spec gate, + 180 Goal-0024 MEM180-BYTEARRAY names
        # (six index/read/write templates over the pinned 30 vector
        # shapes) via VecByteArrayCheck direct emit/verify/run (1449) +
        # VecByteArrayEmitCheck (5920 family + 1610 refusals + 180
        # registered) + spec/baseline gate, + one Goal-0024 THREAD
        # name (killThread#, codegen-owned blocking handler) via
        # KillThreadCheck (108) + KillThreadResumeCheck emitted
        # BLOCK/CONTINUE/RAISE + Loader + scheduler-driven resume proof
        # + fixtures + spec/baseline gate, + three Goal-0024 THREAD
        # names (labelThread#/threadLabel#/isCurrentThreadBound#,
        # plain L1 alias/tag/bound rows) via ThreadLabelOpsCheck (23)
        # + ThreadEmitCheck pins + fixtures + spec/baseline gate, +
        # two Goal-0024 FORK names (fork#/forkOn#, ordinary emitters
        # into the frozen forkConfigured seam) via ForkOpsCheck (57)
        # + ForkEmitCheck (12 + --haskell 5-row O0/O1 native match)
        # + fixtures + spec/baseline gate, + four Goal-0024 SPARK
        # names (par#/spark#/getSpark#/numSparks#, ordinary emitters
        # into the calling fiber's shared scheduler pool) via
        # SparkPrimopCheck (52) + SparkEmitCheck + fixtures +
        # spec/baseline gate, + two Goal-0024 WAIT names
        # (waitRead#/waitWrite#, Codegen-owned blocking handlers
        # into the FdWaitOps poll service, delay# precedent) via
        # FdWaitCheck + FdWaitHaskellCheck + fixtures + spec gate,
        # + two Goal-0024 D5 NAND names (fetchNandWordAddr#/
        # fetchNandIntArray#, handler-owned non-parking resumable
        # SC RMW into NandResume 3W/1R frames) via NandResumeCheck
        # + NandEmitCheck + fixtures + spec gate, + 48 Goal-0024
        # INTDIV names (quot/rem over the pinned 24 integral vector
        # shapes, ordinary emitters into VecIntegralOps) via
        # VecIntegralCheck + VecIntegralEmitCheck + fixtures +
        # spec/baseline gate.
        # Old-row hashes keep
        # the exact check below; new-emitter behavior is evidenced
        # separately by their emitrun tests, never by regenerating this
        # golden.
        self.assertEqual(set(self.live_emitters),
                         set(self.golden["emitters"])
                         | {"indexCharOffAddr#", "mutableByteArrayContents#",
                            "writeWideCharOffAddr#", "byteArrayContents#",
                            "keepAlive#"}
                         | {"addWordC#", "subWordC#", "plusWord2#"}
                         | {"sqrtFloat#", "float2Int#", "float2Double#",
                            "double2Float#"}
                         | {"pdep#", "pext#"}
                         | {"fmaddFloat#", "fmsubFloat#", "fnmaddFloat#",
                            "fnmsubFloat#", "fmaddDouble#", "fmsubDouble#",
                            "fnmaddDouble#", "fnmsubDouble#"}
                         | {"addIntC#", "subIntC#", "timesInt2#"}
                         | {"quotRemInt8#", "quotRemWord8#", "quotRemInt16#",
                            "quotRemWord16#", "quotRemInt32#",
                            "quotRemWord32#"}
                         | {"clz#", "clz8#", "clz16#", "clz32#",
                            "ctz#", "ctz8#", "ctz16#", "ctz32#",
                            "popCnt#", "popCnt8#", "popCnt16#", "popCnt32#",
                            "byteSwap#", "byteSwap16#", "byteSwap32#",
                            "bitReverse#", "bitReverse8#", "bitReverse16#",
                            "bitReverse32#"}
                         | {"popCnt64#", "clz64#", "ctz64#", "byteSwap64#",
                            "bitReverse64#", "pdep64#", "pext64#"}
                         | {"getCurrentCCS#"}
                         | {"pdep8#", "pdep16#", "pdep32#",
                            "pext8#", "pext16#", "pext32#"}
                         | {"quotRemWord2#"}
                         | {"mkWeak#", "mkWeakNoFinalizer#",
                            "addCFinalizerToWeak#", "deRefWeak#",
                            "finalizeWeak#"}
                         | {"ltAddr#", "leAddr#", "gtAddr#", "geAddr#",
                            "neAddr#"}
                         | {"sizeofArray#", "sizeofMutableArray#",
                            "sizeofSmallArray#", "sizeofSmallMutableArray#",
                            "getSizeofSmallMutableArray#", "copyArray#",
                            "copySmallArray#"}
                         | {"minusAddr#", "remAddr#"}
                         | {"timesWord2#", "mulIntMayOflo#"}
                         | {"shrinkSmallMutableArray#"}
                         | {"atomicSwapMutVar#", "atomicModifyMutVar2#",
                            "atomicModifyMutVar_#"}
                         | {"readInt8OffAddr#", "writeInt8OffAddr#",
                            "readCharOffAddr#", "writeCharOffAddr#",
                            "readWord8OffAddrAsChar#",
                            "writeWord8OffAddrAsChar#",
                            "readInt32OffAddr#", "readWord32OffAddr#",
                            "writeInt32OffAddr#", "writeWord32OffAddr#",
                            "readFloatOffAddr#", "writeFloatOffAddr#",
                            "indexInt8OffAddr#", "indexWord8OffAddr#",
                            "indexWord8OffAddrAsChar#",
                            "indexInt32OffAddr#", "indexWord32OffAddr#",
                            "indexFloatOffAddr#"}
                         | {"prefetchByteArray0#", "prefetchByteArray1#",
                            "prefetchByteArray2#", "prefetchByteArray3#",
                            "prefetchMutableByteArray0#",
                            "prefetchMutableByteArray1#",
                            "prefetchMutableByteArray2#",
                            "prefetchMutableByteArray3#",
                            "prefetchAddr0#", "prefetchAddr1#",
                            "prefetchAddr2#", "prefetchAddr3#",
                            "prefetchValue0#", "prefetchValue1#",
                            "prefetchValue2#", "prefetchValue3#"}
                         | {"raiseUnderflow#", "raiseOverflow#",
                            "raiseDivZero#"}
                         | {"decodeDouble_2Int#", "decodeDouble_Int64#",
                            "decodeFloat_Int#"}
                         | {"getCCSOf#", "clearCCS#"}
                         | {"cloneArray#", "cloneSmallArray#",
                            "thawArray#", "thawSmallArray#",
                            "unsafeThawArray#", "unsafeThawSmallArray#"}
                         | {"setAddrRange#"}
                         | {"delay#"}
                         | {"atomicReadIntArray#", "atomicWriteIntArray#",
                            "casIntArray#", "casInt32Array#",
                            "casInt64Array#", "fetchAddIntArray#",
                            "fetchSubIntArray#", "fetchAndIntArray#",
                            "fetchOrIntArray#", "fetchXorIntArray#"}
                         | {"makeStablePtr#", "deRefStablePtr#",
                            "eqStablePtr#"}
                         | {"readIntOffAddr#", "writeIntOffAddr#",
                            "indexIntOffAddr#", "readWordOffAddr#",
                            "writeWordOffAddr#", "indexWordOffAddr#",
                            "readInt64OffAddr#", "writeInt64OffAddr#",
                            "indexInt64OffAddr#", "readWord64OffAddr#",
                            "writeWord64OffAddr#", "indexWord64OffAddr#",
                            "readDoubleOffAddr#", "writeDoubleOffAddr#",
                            "indexDoubleOffAddr#",
                            "readWord8OffAddrAsInt#",
                            "writeWord8OffAddrAsInt#",
                            "indexWord8OffAddrAsInt#",
                            "readWord8OffAddrAsWord#",
                            "writeWord8OffAddrAsWord#",
                            "indexWord8OffAddrAsWord#",
                            "readWord8OffAddrAsInt64#",
                            "writeWord8OffAddrAsInt64#",
                            "indexWord8OffAddrAsInt64#",
                            "readWord8OffAddrAsWord64#",
                            "writeWord8OffAddrAsWord64#",
                            "indexWord8OffAddrAsWord64#",
                            "readWord8OffAddrAsDouble#",
                            "writeWord8OffAddrAsDouble#",
                            "indexWord8OffAddrAsDouble#"}
                         | {"readWord8OffAddrAsWideChar#",
                            "writeWord8OffAddrAsWideChar#",
                            "indexWord8OffAddrAsWideChar#",
                            "readWord8OffAddrAsInt32#",
                            "writeWord8OffAddrAsInt32#",
                            "indexWord8OffAddrAsInt32#",
                            "readWord8OffAddrAsWord32#",
                            "writeWord8OffAddrAsWord32#",
                            "indexWord8OffAddrAsWord32#",
                            "readWord8OffAddrAsFloat#",
                            "writeWord8OffAddrAsFloat#",
                            "indexWord8OffAddrAsFloat#",
                            "indexWideCharOffAddr#"}
                         | {"readInt16OffAddr#", "writeInt16OffAddr#",
                            "indexInt16OffAddr#",
                            "readWord16OffAddr#", "writeWord16OffAddr#",
                            "indexWord16OffAddr#",
                            "readWord8OffAddrAsInt16#",
                            "writeWord8OffAddrAsInt16#",
                            "indexWord8OffAddrAsInt16#",
                            "readWord8OffAddrAsWord16#",
                            "writeWord8OffAddrAsWord16#",
                            "indexWord8OffAddrAsWord16#"}
                         | {"yield#"}
                         | {"atomicReadWordAddr#", "atomicWriteWordAddr#",
                            "atomicCasWordAddr#",
                            "atomicExchangeWordAddr#",
                            "fetchAddWordAddr#", "fetchSubWordAddr#",
                            "fetchAndWordAddr#", "fetchOrWordAddr#",
                            "fetchXorWordAddr#"}
                         | {"copyAddrToAddr#",
                            "copyAddrToAddrNonOverlapping#",
                            "copyByteArrayToAddr#",
                            "copyMutableByteArrayToAddr#",
                            "copyAddrToByteArray#"}
                         | {"traceEvent#", "traceBinaryEvent#",
                            "traceMarker#"}
                         | {"expDouble#", "expm1Double#", "logDouble#",
                            "log1pDouble#", "sinDouble#", "cosDouble#",
                            "tanDouble#", "asinDouble#", "acosDouble#",
                            "atanDouble#", "sinhDouble#", "coshDouble#",
                            "tanhDouble#", "asinhDouble#", "acoshDouble#",
                            "atanhDouble#", "**##", "expFloat#",
                            "expm1Float#", "logFloat#", "log1pFloat#",
                            "sinFloat#", "cosFloat#", "tanFloat#",
                            "asinFloat#", "acosFloat#", "atanFloat#",
                            "sinhFloat#", "coshFloat#", "tanhFloat#",
                            "asinhFloat#", "acoshFloat#", "atanhFloat#",
                            "powerFloat#"}
                         | {"minDouble#", "maxDouble#",
                            "minFloat#", "maxFloat#"}
                         | {"readAddrOffAddr#"}
                         | {"indexAddrOffAddr#", "writeAddrOffAddr#",
                            "indexWord8OffAddrAsAddr#",
                            "readWord8OffAddrAsAddr#",
                            "writeWord8OffAddrAsAddr#", "addr2Int#",
                            "int2Addr#"}
                         | {"indexAddrArray#", "readAddrArray#",
                            "writeAddrArray#", "indexWord8ArrayAsAddr#",
                            "readWord8ArrayAsAddr#",
                            "writeWord8ArrayAsAddr#"}
                         | {"atomicCasWord32Addr#",
                            "atomicCasWord64Addr#"}
                         | {"indexStablePtrArray#", "readStablePtrArray#",
                            "writeStablePtrArray#",
                            "indexWord8ArrayAsStablePtr#",
                            "readWord8ArrayAsStablePtr#",
                            "writeWord8ArrayAsStablePtr#",
                            "indexStablePtrOffAddr#", "readStablePtrOffAddr#",
                            "writeStablePtrOffAddr#",
                            "indexWord8OffAddrAsStablePtr#",
                            "readWord8OffAddrAsStablePtr#",
                            "writeWord8OffAddrAsStablePtr#"}
                         | {"myThreadId#", "threadStatus#"}
                         | {"killThread#"}
                         | {"labelThread#", "threadLabel#", "isCurrentThreadBound#"}
                         | {"fork#", "forkOn#"}
                         | {"par#", "spark#", "getSpark#", "numSparks#"}
                         | {"waitRead#", "waitWrite#"}
                         | {"fetchNandWordAddr#", "fetchNandIntArray#"}
                         | {"indexDoubleArrayAsDoubleX2#", "indexDoubleArrayAsDoubleX4#", "indexDoubleArrayAsDoubleX8#",
                            "indexDoubleX2Array#", "indexDoubleX4Array#", "indexDoubleX8Array#",
                            "indexFloatArrayAsFloatX16#", "indexFloatArrayAsFloatX4#", "indexFloatArrayAsFloatX8#",
                            "indexFloatX16Array#", "indexFloatX4Array#", "indexFloatX8Array#",
                            "indexInt16ArrayAsInt16X16#", "indexInt16ArrayAsInt16X32#", "indexInt16ArrayAsInt16X8#",
                            "indexInt16X16Array#", "indexInt16X32Array#", "indexInt16X8Array#",
                            "indexInt32ArrayAsInt32X16#", "indexInt32ArrayAsInt32X4#", "indexInt32ArrayAsInt32X8#",
                            "indexInt32X16Array#", "indexInt32X4Array#", "indexInt32X8Array#",
                            "indexInt64ArrayAsInt64X2#", "indexInt64ArrayAsInt64X4#", "indexInt64ArrayAsInt64X8#",
                            "indexInt64X2Array#", "indexInt64X4Array#", "indexInt64X8Array#",
                            "indexInt8ArrayAsInt8X16#", "indexInt8ArrayAsInt8X32#", "indexInt8ArrayAsInt8X64#",
                            "indexInt8X16Array#", "indexInt8X32Array#", "indexInt8X64Array#",
                            "indexWord16ArrayAsWord16X16#", "indexWord16ArrayAsWord16X32#", "indexWord16ArrayAsWord16X8#",
                            "indexWord16X16Array#", "indexWord16X32Array#", "indexWord16X8Array#",
                            "indexWord32ArrayAsWord32X16#", "indexWord32ArrayAsWord32X4#", "indexWord32ArrayAsWord32X8#",
                            "indexWord32X16Array#", "indexWord32X4Array#", "indexWord32X8Array#",
                            "indexWord64ArrayAsWord64X2#", "indexWord64ArrayAsWord64X4#", "indexWord64ArrayAsWord64X8#",
                            "indexWord64X2Array#", "indexWord64X4Array#", "indexWord64X8Array#",
                            "indexWord8ArrayAsWord8X16#", "indexWord8ArrayAsWord8X32#", "indexWord8ArrayAsWord8X64#",
                            "indexWord8X16Array#", "indexWord8X32Array#", "indexWord8X64Array#",
                            "readDoubleArrayAsDoubleX2#", "readDoubleArrayAsDoubleX4#", "readDoubleArrayAsDoubleX8#",
                            "readDoubleX2Array#", "readDoubleX4Array#", "readDoubleX8Array#",
                            "readFloatArrayAsFloatX16#", "readFloatArrayAsFloatX4#", "readFloatArrayAsFloatX8#",
                            "readFloatX16Array#", "readFloatX4Array#", "readFloatX8Array#",
                            "readInt16ArrayAsInt16X16#", "readInt16ArrayAsInt16X32#", "readInt16ArrayAsInt16X8#",
                            "readInt16X16Array#", "readInt16X32Array#", "readInt16X8Array#",
                            "readInt32ArrayAsInt32X16#", "readInt32ArrayAsInt32X4#", "readInt32ArrayAsInt32X8#",
                            "readInt32X16Array#", "readInt32X4Array#", "readInt32X8Array#",
                            "readInt64ArrayAsInt64X2#", "readInt64ArrayAsInt64X4#", "readInt64ArrayAsInt64X8#",
                            "readInt64X2Array#", "readInt64X4Array#", "readInt64X8Array#",
                            "readInt8ArrayAsInt8X16#", "readInt8ArrayAsInt8X32#", "readInt8ArrayAsInt8X64#",
                            "readInt8X16Array#", "readInt8X32Array#", "readInt8X64Array#",
                            "readWord16ArrayAsWord16X16#", "readWord16ArrayAsWord16X32#", "readWord16ArrayAsWord16X8#",
                            "readWord16X16Array#", "readWord16X32Array#", "readWord16X8Array#",
                            "readWord32ArrayAsWord32X16#", "readWord32ArrayAsWord32X4#", "readWord32ArrayAsWord32X8#",
                            "readWord32X16Array#", "readWord32X4Array#", "readWord32X8Array#",
                            "readWord64ArrayAsWord64X2#", "readWord64ArrayAsWord64X4#", "readWord64ArrayAsWord64X8#",
                            "readWord64X2Array#", "readWord64X4Array#", "readWord64X8Array#",
                            "readWord8ArrayAsWord8X16#", "readWord8ArrayAsWord8X32#", "readWord8ArrayAsWord8X64#",
                            "readWord8X16Array#", "readWord8X32Array#", "readWord8X64Array#",
                            "writeDoubleArrayAsDoubleX2#", "writeDoubleArrayAsDoubleX4#", "writeDoubleArrayAsDoubleX8#",
                            "writeDoubleX2Array#", "writeDoubleX4Array#", "writeDoubleX8Array#",
                            "writeFloatArrayAsFloatX16#", "writeFloatArrayAsFloatX4#", "writeFloatArrayAsFloatX8#",
                            "writeFloatX16Array#", "writeFloatX4Array#", "writeFloatX8Array#",
                            "writeInt16ArrayAsInt16X16#", "writeInt16ArrayAsInt16X32#", "writeInt16ArrayAsInt16X8#",
                            "writeInt16X16Array#", "writeInt16X32Array#", "writeInt16X8Array#",
                            "writeInt32ArrayAsInt32X16#", "writeInt32ArrayAsInt32X4#", "writeInt32ArrayAsInt32X8#",
                            "writeInt32X16Array#", "writeInt32X4Array#", "writeInt32X8Array#",
                            "writeInt64ArrayAsInt64X2#", "writeInt64ArrayAsInt64X4#", "writeInt64ArrayAsInt64X8#",
                            "writeInt64X2Array#", "writeInt64X4Array#", "writeInt64X8Array#",
                            "writeInt8ArrayAsInt8X16#", "writeInt8ArrayAsInt8X32#", "writeInt8ArrayAsInt8X64#",
                            "writeInt8X16Array#", "writeInt8X32Array#", "writeInt8X64Array#",
                            "writeWord16ArrayAsWord16X16#", "writeWord16ArrayAsWord16X32#", "writeWord16ArrayAsWord16X8#",
                            "writeWord16X16Array#", "writeWord16X32Array#", "writeWord16X8Array#",
                            "writeWord32ArrayAsWord32X16#", "writeWord32ArrayAsWord32X4#", "writeWord32ArrayAsWord32X8#",
                            "writeWord32X16Array#", "writeWord32X4Array#", "writeWord32X8Array#",
                            "writeWord64ArrayAsWord64X2#", "writeWord64ArrayAsWord64X4#", "writeWord64ArrayAsWord64X8#",
                            "writeWord64X2Array#", "writeWord64X4Array#", "writeWord64X8Array#",
                            "writeWord8ArrayAsWord8X16#", "writeWord8ArrayAsWord8X32#", "writeWord8ArrayAsWord8X64#",
                            "writeWord8X16Array#", "writeWord8X32Array#", "writeWord8X64Array#"}
                         | {"quotInt16X16#", "quotInt16X32#", "quotInt16X8#",
                            "quotInt32X16#", "quotInt32X4#", "quotInt32X8#",
                            "quotInt64X2#", "quotInt64X4#", "quotInt64X8#",
                            "quotInt8X16#", "quotInt8X32#", "quotInt8X64#",
                            "quotWord16X16#", "quotWord16X32#", "quotWord16X8#",
                            "quotWord32X16#", "quotWord32X4#", "quotWord32X8#",
                            "quotWord64X2#", "quotWord64X4#", "quotWord64X8#",
                            "quotWord8X16#", "quotWord8X32#", "quotWord8X64#",
                            "remInt16X16#", "remInt16X32#", "remInt16X8#",
                            "remInt32X16#", "remInt32X4#", "remInt32X8#",
                            "remInt64X2#", "remInt64X4#", "remInt64X8#",
                            "remInt8X16#", "remInt8X32#", "remInt8X64#",
                            "remWord16X16#", "remWord16X32#", "remWord16X8#",
                            "remWord32X16#", "remWord32X4#", "remWord32X8#",
                            "remWord64X2#", "remWord64X4#", "remWord64X8#",
                            "remWord8X16#", "remWord8X32#", "remWord8X64#"}
                         | {"divideDoubleX2#", "divideDoubleX4#", "divideDoubleX8#",
                            "divideFloatX16#", "divideFloatX4#", "divideFloatX8#",
                            "fmaddDoubleX2#", "fmaddDoubleX4#", "fmaddDoubleX8#",
                            "fmaddFloatX16#", "fmaddFloatX4#", "fmaddFloatX8#",
                            "fmsubDoubleX2#", "fmsubDoubleX4#", "fmsubDoubleX8#",
                            "fmsubFloatX16#", "fmsubFloatX4#", "fmsubFloatX8#",
                            "fnmaddDoubleX2#", "fnmaddDoubleX4#", "fnmaddDoubleX8#",
                            "fnmaddFloatX16#", "fnmaddFloatX4#", "fnmaddFloatX8#",
                            "fnmsubDoubleX2#", "fnmsubDoubleX4#", "fnmsubDoubleX8#",
                            "fnmsubFloatX16#", "fnmsubFloatX4#", "fnmsubFloatX8#",
                            "maxDoubleX2#", "maxDoubleX4#", "maxDoubleX8#",
                            "maxFloatX16#", "maxFloatX4#", "maxFloatX8#",
                            "maxInt16X16#", "maxInt16X32#", "maxInt16X8#",
                            "maxInt32X16#", "maxInt32X4#", "maxInt32X8#",
                            "maxInt64X2#", "maxInt64X4#", "maxInt64X8#",
                            "maxInt8X16#", "maxInt8X32#", "maxInt8X64#",
                            "maxWord16X16#", "maxWord16X32#", "maxWord16X8#",
                            "maxWord32X16#", "maxWord32X4#", "maxWord32X8#",
                            "maxWord64X2#", "maxWord64X4#", "maxWord64X8#",
                            "maxWord8X16#", "maxWord8X32#", "maxWord8X64#",
                            "minDoubleX2#", "minDoubleX4#", "minDoubleX8#",
                            "minFloatX16#", "minFloatX4#", "minFloatX8#",
                            "minInt16X16#", "minInt16X32#", "minInt16X8#",
                            "minInt32X16#", "minInt32X4#", "minInt32X8#",
                            "minInt64X2#", "minInt64X4#", "minInt64X8#",
                            "minInt8X16#", "minInt8X32#", "minInt8X64#",
                            "minWord16X16#", "minWord16X32#", "minWord16X8#",
                            "minWord32X16#", "minWord32X4#", "minWord32X8#",
                            "minWord64X2#", "minWord64X4#", "minWord64X8#",
                            "minWord8X16#", "minWord8X32#", "minWord8X64#",
                            "minusDoubleX2#", "minusDoubleX4#", "minusDoubleX8#",
                            "minusFloatX16#", "minusFloatX4#", "minusFloatX8#",
                            "minusInt16X16#", "minusInt16X32#", "minusInt16X8#",
                            "minusInt32X16#", "minusInt32X4#", "minusInt32X8#",
                            "minusInt64X2#", "minusInt64X4#", "minusInt64X8#",
                            "minusInt8X16#", "minusInt8X32#", "minusInt8X64#",
                            "minusWord16X16#", "minusWord16X32#", "minusWord16X8#",
                            "minusWord32X16#", "minusWord32X4#", "minusWord32X8#",
                            "minusWord64X2#", "minusWord64X4#", "minusWord64X8#",
                            "minusWord8X16#", "minusWord8X32#", "minusWord8X64#",
                            "negateDoubleX2#", "negateDoubleX4#", "negateDoubleX8#",
                            "negateFloatX16#", "negateFloatX4#", "negateFloatX8#",
                            "negateInt16X16#", "negateInt16X32#", "negateInt16X8#",
                            "negateInt32X16#", "negateInt32X4#", "negateInt32X8#",
                            "negateInt64X2#", "negateInt64X4#", "negateInt64X8#",
                            "negateInt8X16#", "negateInt8X32#", "negateInt8X64#",
                            "plusDoubleX2#", "plusDoubleX4#", "plusDoubleX8#",
                            "plusFloatX16#", "plusFloatX4#", "plusFloatX8#",
                            "plusInt16X16#", "plusInt16X32#", "plusInt16X8#",
                            "plusInt32X16#", "plusInt32X4#", "plusInt32X8#",
                            "plusInt64X2#", "plusInt64X4#", "plusInt64X8#",
                            "plusInt8X16#", "plusInt8X32#", "plusInt8X64#",
                            "plusWord16X16#", "plusWord16X32#", "plusWord16X8#",
                            "plusWord32X16#", "plusWord32X4#", "plusWord32X8#",
                            "plusWord64X2#", "plusWord64X4#", "plusWord64X8#",
                            "plusWord8X16#", "plusWord8X32#", "plusWord8X64#",
                            "timesDoubleX2#", "timesDoubleX4#", "timesDoubleX8#",
                            "timesFloatX16#", "timesFloatX4#", "timesFloatX8#",
                            "timesInt16X16#", "timesInt16X32#", "timesInt16X8#",
                            "timesInt32X16#", "timesInt32X4#", "timesInt32X8#",
                            "timesInt64X2#", "timesInt64X4#", "timesInt64X8#",
                            "timesInt8X16#", "timesInt8X32#", "timesInt8X64#",
                            "timesWord16X16#", "timesWord16X32#", "timesWord16X8#",
                            "timesWord32X16#", "timesWord32X4#", "timesWord32X8#",
                            "timesWord64X2#", "timesWord64X4#", "timesWord64X8#",
                            "timesWord8X16#", "timesWord8X32#", "timesWord8X64#"}
                         | {"broadcastDoubleX2#", "broadcastDoubleX4#", "broadcastDoubleX8#",
                            "broadcastFloatX16#", "broadcastFloatX4#", "broadcastFloatX8#",
                            "broadcastInt16X16#", "broadcastInt16X32#", "broadcastInt16X8#",
                            "broadcastInt32X16#", "broadcastInt32X4#", "broadcastInt32X8#",
                            "broadcastInt64X2#", "broadcastInt64X4#", "broadcastInt64X8#",
                            "broadcastInt8X16#", "broadcastInt8X32#", "broadcastInt8X64#",
                            "broadcastWord16X16#", "broadcastWord16X32#", "broadcastWord16X8#",
                            "broadcastWord32X16#", "broadcastWord32X4#", "broadcastWord32X8#",
                            "broadcastWord64X2#", "broadcastWord64X4#", "broadcastWord64X8#",
                            "broadcastWord8X16#", "broadcastWord8X32#", "broadcastWord8X64#",
                            "insertDoubleX2#", "insertDoubleX4#", "insertDoubleX8#",
                            "insertFloatX16#", "insertFloatX4#", "insertFloatX8#",
                            "insertInt16X16#", "insertInt16X32#", "insertInt16X8#",
                            "insertInt32X16#", "insertInt32X4#", "insertInt32X8#",
                            "insertInt64X2#", "insertInt64X4#", "insertInt64X8#",
                            "insertInt8X16#", "insertInt8X32#", "insertInt8X64#",
                            "insertWord16X16#", "insertWord16X32#", "insertWord16X8#",
                            "insertWord32X16#", "insertWord32X4#", "insertWord32X8#",
                            "insertWord64X2#", "insertWord64X4#", "insertWord64X8#",
                            "insertWord8X16#", "insertWord8X32#", "insertWord8X64#",
                            "packDoubleX2#", "packDoubleX4#", "packDoubleX8#",
                            "packFloatX16#", "packFloatX4#", "packFloatX8#",
                            "packInt16X16#", "packInt16X32#", "packInt16X8#",
                            "packInt32X16#", "packInt32X4#", "packInt32X8#",
                            "packInt64X2#", "packInt64X4#", "packInt64X8#",
                            "packInt8X16#", "packInt8X32#", "packInt8X64#",
                            "packWord16X16#", "packWord16X32#", "packWord16X8#",
                            "packWord32X16#", "packWord32X4#", "packWord32X8#",
                            "packWord64X2#", "packWord64X4#", "packWord64X8#",
                            "packWord8X16#", "packWord8X32#", "packWord8X64#",
                            "shuffleDoubleX2#", "shuffleDoubleX4#", "shuffleDoubleX8#",
                            "shuffleFloatX16#", "shuffleFloatX4#", "shuffleFloatX8#",
                            "shuffleInt16X16#", "shuffleInt16X32#", "shuffleInt16X8#",
                            "shuffleInt32X16#", "shuffleInt32X4#", "shuffleInt32X8#",
                            "shuffleInt64X2#", "shuffleInt64X4#", "shuffleInt64X8#",
                            "shuffleInt8X16#", "shuffleInt8X32#", "shuffleInt8X64#",
                            "shuffleWord16X16#", "shuffleWord16X32#", "shuffleWord16X8#",
                            "shuffleWord32X16#", "shuffleWord32X4#", "shuffleWord32X8#",
                            "shuffleWord64X2#", "shuffleWord64X4#", "shuffleWord64X8#",
                            "shuffleWord8X16#", "shuffleWord8X32#", "shuffleWord8X64#",
                            "unpackDoubleX2#", "unpackDoubleX4#", "unpackDoubleX8#",
                            "unpackFloatX16#", "unpackFloatX4#", "unpackFloatX8#",
                            "unpackInt16X16#", "unpackInt16X32#", "unpackInt16X8#",
                            "unpackInt32X16#", "unpackInt32X4#", "unpackInt32X8#",
                            "unpackInt64X2#", "unpackInt64X4#", "unpackInt64X8#",
                            "unpackInt8X16#", "unpackInt8X32#", "unpackInt8X64#",
                            "unpackWord16X16#", "unpackWord16X32#", "unpackWord16X8#",
                            "unpackWord32X16#", "unpackWord32X4#", "unpackWord32X8#",
                            "unpackWord64X2#", "unpackWord64X4#", "unpackWord64X8#",
                            "unpackWord8X16#", "unpackWord8X32#", "unpackWord8X64#"}
                         | {"indexDoubleOffAddrAsDoubleX2#", "indexDoubleOffAddrAsDoubleX4#", "indexDoubleOffAddrAsDoubleX8#",
                            "indexDoubleX2OffAddr#", "indexDoubleX4OffAddr#", "indexDoubleX8OffAddr#",
                            "indexFloatOffAddrAsFloatX16#", "indexFloatOffAddrAsFloatX4#", "indexFloatOffAddrAsFloatX8#",
                            "indexFloatX16OffAddr#", "indexFloatX4OffAddr#", "indexFloatX8OffAddr#",
                            "indexInt16OffAddrAsInt16X16#", "indexInt16OffAddrAsInt16X32#", "indexInt16OffAddrAsInt16X8#",
                            "indexInt16X16OffAddr#", "indexInt16X32OffAddr#", "indexInt16X8OffAddr#",
                            "indexInt32OffAddrAsInt32X16#", "indexInt32OffAddrAsInt32X4#", "indexInt32OffAddrAsInt32X8#",
                            "indexInt32X16OffAddr#", "indexInt32X4OffAddr#", "indexInt32X8OffAddr#",
                            "indexInt64OffAddrAsInt64X2#", "indexInt64OffAddrAsInt64X4#", "indexInt64OffAddrAsInt64X8#",
                            "indexInt64X2OffAddr#", "indexInt64X4OffAddr#", "indexInt64X8OffAddr#",
                            "indexInt8OffAddrAsInt8X16#", "indexInt8OffAddrAsInt8X32#", "indexInt8OffAddrAsInt8X64#",
                            "indexInt8X16OffAddr#", "indexInt8X32OffAddr#", "indexInt8X64OffAddr#",
                            "indexWord16OffAddrAsWord16X16#", "indexWord16OffAddrAsWord16X32#", "indexWord16OffAddrAsWord16X8#",
                            "indexWord16X16OffAddr#", "indexWord16X32OffAddr#", "indexWord16X8OffAddr#",
                            "indexWord32OffAddrAsWord32X16#", "indexWord32OffAddrAsWord32X4#", "indexWord32OffAddrAsWord32X8#",
                            "indexWord32X16OffAddr#", "indexWord32X4OffAddr#", "indexWord32X8OffAddr#",
                            "indexWord64OffAddrAsWord64X2#", "indexWord64OffAddrAsWord64X4#", "indexWord64OffAddrAsWord64X8#",
                            "indexWord64X2OffAddr#", "indexWord64X4OffAddr#", "indexWord64X8OffAddr#",
                            "indexWord8OffAddrAsWord8X16#", "indexWord8OffAddrAsWord8X32#", "indexWord8OffAddrAsWord8X64#",
                            "indexWord8X16OffAddr#", "indexWord8X32OffAddr#", "indexWord8X64OffAddr#",
                            "readDoubleOffAddrAsDoubleX2#", "readDoubleOffAddrAsDoubleX4#", "readDoubleOffAddrAsDoubleX8#",
                            "readDoubleX2OffAddr#", "readDoubleX4OffAddr#", "readDoubleX8OffAddr#",
                            "readFloatOffAddrAsFloatX16#", "readFloatOffAddrAsFloatX4#", "readFloatOffAddrAsFloatX8#",
                            "readFloatX16OffAddr#", "readFloatX4OffAddr#", "readFloatX8OffAddr#",
                            "readInt16OffAddrAsInt16X16#", "readInt16OffAddrAsInt16X32#", "readInt16OffAddrAsInt16X8#",
                            "readInt16X16OffAddr#", "readInt16X32OffAddr#", "readInt16X8OffAddr#",
                            "readInt32OffAddrAsInt32X16#", "readInt32OffAddrAsInt32X4#", "readInt32OffAddrAsInt32X8#",
                            "readInt32X16OffAddr#", "readInt32X4OffAddr#", "readInt32X8OffAddr#",
                            "readInt64OffAddrAsInt64X2#", "readInt64OffAddrAsInt64X4#", "readInt64OffAddrAsInt64X8#",
                            "readInt64X2OffAddr#", "readInt64X4OffAddr#", "readInt64X8OffAddr#",
                            "readInt8OffAddrAsInt8X16#", "readInt8OffAddrAsInt8X32#", "readInt8OffAddrAsInt8X64#",
                            "readInt8X16OffAddr#", "readInt8X32OffAddr#", "readInt8X64OffAddr#",
                            "readWord16OffAddrAsWord16X16#", "readWord16OffAddrAsWord16X32#", "readWord16OffAddrAsWord16X8#",
                            "readWord16X16OffAddr#", "readWord16X32OffAddr#", "readWord16X8OffAddr#",
                            "readWord32OffAddrAsWord32X16#", "readWord32OffAddrAsWord32X4#", "readWord32OffAddrAsWord32X8#",
                            "readWord32X16OffAddr#", "readWord32X4OffAddr#", "readWord32X8OffAddr#",
                            "readWord64OffAddrAsWord64X2#", "readWord64OffAddrAsWord64X4#", "readWord64OffAddrAsWord64X8#",
                            "readWord64X2OffAddr#", "readWord64X4OffAddr#", "readWord64X8OffAddr#",
                            "readWord8OffAddrAsWord8X16#", "readWord8OffAddrAsWord8X32#", "readWord8OffAddrAsWord8X64#",
                            "readWord8X16OffAddr#", "readWord8X32OffAddr#", "readWord8X64OffAddr#",
                            "writeDoubleOffAddrAsDoubleX2#", "writeDoubleOffAddrAsDoubleX4#", "writeDoubleOffAddrAsDoubleX8#",
                            "writeDoubleX2OffAddr#", "writeDoubleX4OffAddr#", "writeDoubleX8OffAddr#",
                            "writeFloatOffAddrAsFloatX16#", "writeFloatOffAddrAsFloatX4#", "writeFloatOffAddrAsFloatX8#",
                            "writeFloatX16OffAddr#", "writeFloatX4OffAddr#", "writeFloatX8OffAddr#",
                            "writeInt16OffAddrAsInt16X16#", "writeInt16OffAddrAsInt16X32#", "writeInt16OffAddrAsInt16X8#",
                            "writeInt16X16OffAddr#", "writeInt16X32OffAddr#", "writeInt16X8OffAddr#",
                            "writeInt32OffAddrAsInt32X16#", "writeInt32OffAddrAsInt32X4#", "writeInt32OffAddrAsInt32X8#",
                            "writeInt32X16OffAddr#", "writeInt32X4OffAddr#", "writeInt32X8OffAddr#",
                            "writeInt64OffAddrAsInt64X2#", "writeInt64OffAddrAsInt64X4#", "writeInt64OffAddrAsInt64X8#",
                            "writeInt64X2OffAddr#", "writeInt64X4OffAddr#", "writeInt64X8OffAddr#",
                            "writeInt8OffAddrAsInt8X16#", "writeInt8OffAddrAsInt8X32#", "writeInt8OffAddrAsInt8X64#",
                            "writeInt8X16OffAddr#", "writeInt8X32OffAddr#", "writeInt8X64OffAddr#",
                            "writeWord16OffAddrAsWord16X16#", "writeWord16OffAddrAsWord16X32#", "writeWord16OffAddrAsWord16X8#",
                            "writeWord16X16OffAddr#", "writeWord16X32OffAddr#", "writeWord16X8OffAddr#",
                            "writeWord32OffAddrAsWord32X16#", "writeWord32OffAddrAsWord32X4#", "writeWord32OffAddrAsWord32X8#",
                            "writeWord32X16OffAddr#", "writeWord32X4OffAddr#", "writeWord32X8OffAddr#",
                            "writeWord64OffAddrAsWord64X2#", "writeWord64OffAddrAsWord64X4#", "writeWord64OffAddrAsWord64X8#",
                            "writeWord64X2OffAddr#", "writeWord64X4OffAddr#", "writeWord64X8OffAddr#",
                            "writeWord8OffAddrAsWord8X16#", "writeWord8OffAddrAsWord8X32#", "writeWord8OffAddrAsWord8X64#",
                            "writeWord8X16OffAddr#", "writeWord8X32OffAddr#", "writeWord8X64OffAddr#"}
                         | {"atomicCasAddrAddr#", "atomicExchangeAddrAddr#",
                            "casInt16Array#", "casInt8Array#", "catchSTM#"})
        old_live = {n: v for n, v in self.live_emitters.items()
                    if n in self.golden["emitters"]}
        check_emitters(self.golden["emitters"], old_live)

    def test_fixture_compiles_match_golden(self) -> None:
        # Reviewed oracle change (mechanical): the Goal-0024 single-void
        # surplus admission migrates failclosed/ZUser g refused->function,
        # so its class/link rows pin the newly lowered bytes. The S6
        # unknown REF+VOID admission likewise migrates failclosed/FAct u
        # refused->function. The Hello205 rrvE binder addition migrates
        # failclosed/FVoidKeep's link row (standalone import-missing
        # refusal for rrvE, same reason as puE/mvE; class bytes
        # unchanged). All other fixture rows keep their S2b bytes; the
        # migrations are evidenced by KnownOversatVoidCheck (S5: 66,
        # S6: 108) + CompilerAbiCheck FC-5/CF-1 + S1-VK (mvE/rrvE
        # admit/link/run) + CS1-10.
        # Root accounting 2026-10-13: the scan also sees exactly the nine
        # post-freeze MD5 foreign-fixture docs, admitted through the
        # dedicated MD5 admission path (docs/adr/0015-allowlist-v4.json +
        # CompilerAbiCheck v4 rows + FingerprintMd5Check), never through
        # this golden. The original bound fixture set compares unchanged
        # above; the new set is an exact explicit allowlist, not a
        # dynamic ignore — any tenth new doc still fails.
        # ka7 stack-clone seam accounting: the scan also sees exactly the
        # six clone-fixture docs, admitted through the dedicated primcall
        # seam (Admission.cloneMyStack + Codegen.emitCloneStack +
        # CompilerAbiCheck CLONE rows + StackCloneCheck), never through
        # this golden. Exact explicit allowlist — any seventh new doc
        # still fails.
        # libdw-disabled accounting: the eleven v5 row fixtures, admitted
        # through the dedicated foreign/label path (Admission.libdwDisabled
        # + Codegen.emitLibdw/loadLibdwLabel + CompilerAbiCheck libdw rows),
        # never through this golden. Exact explicit allowlist.
        # F1 profile-ID accounting: the five Reader profile-boundary
        # fixtures (each/both/wrong-type), refused at Reader intake
        # before any call/label admission (Reader SUPPORTED_PROFILE +
        # CompilerAbiCheck refuseProfile rows), never through this
        # golden. Exact explicit allowlist.
        # Hello StackDecode accounting: the twenty decode-fixture docs
        # (13 ok + literal-0 + 5 refusals + aToWord), admitted through
        # the dedicated primcall seam (Admission.stackDecodePrimcall +
        # Codegen.emitStackDecode + CompilerAbiCheck DECODE rows +
        # StackDecodeExecCheck), never through this golden. Exact
        # explicit allowlist — any twenty-first new doc still fails.
        # S6X void-arity accounting: the one multi-ref-void doc,
        # admitted through the extended S6 opt-in in genericApply
        # (CompilerAbiCheck S6X rows), never through this golden.
        # MINMAX accounting: the five minmax docs (1 positive + 4
        # refusals), admitted through ordinary primop admission
        # (MinMaxFamily emitters + MinMaxCheck emit/verify/run),
        # never through this golden. Exact explicit allowlist.
        # MEM180-BYTEARRAY accounting: the eight vec-bytearray docs (1
        # positive + 7 refusals), admitted through ordinary primop
        # admission (VecByteArrayFamily emitters + VecByteArrayCheck
        # 1449 + VecByteArrayEmitCheck 5920/1610/180), never through
        # this golden. Exact explicit allowlist.
        # THREAD-KILL accounting: the four thread/KillThread docs (2
        # positives incl. non-tail coverage + 2 refusals), admitted
        # through ordinary primop admission (ThreadFamily handler +
        # KillThreadCheck 108 + KillThreadResumeCheck), never through
        # this golden. Exact explicit allowlist.
        # THREAD-LABEL accounting: the four thread/Label docs (1
        # positive covering all three label rows + 3 refusals),
        # admitted through ordinary primop admission (ThreadFamily
        # emitters + ThreadLabelOpsCheck 23 + ThreadEmitCheck pins),
        # never through this golden. Exact explicit allowlist.
        # HELLO-FFI accounting: the 53 iconv/posix-fd/posix-term docs
        # (Hello frontier shapes; Ok positives admit only as their
        # label rows wire, negatives always refuse), covered by
        # FFIAdmissionCheck verdict pins, never through this golden.
        # Exact explicit allowlist.
        # F-A2 accounting: the three addrpointer docs (1 positive + 2
        # refusals), admitted through ordinary primop admission
        # (AddrPointerFamily emitter + AddrPointerCheck runtime),
        # never through this golden. Exact explicit allowlist.
        # L2a accounting: the five offaddrpointer docs (1 positive + 4
        # refusals), admitted through ordinary primop admission
        # (OffAddrPointerFamily emitters + EmitCheck/Runtime checks),
        # never through this golden. Exact explicit allowlist.
        # L2b accounting: the five bytearraypointer docs (1 positive + 4
        # refusals), admitted through ordinary primop admission
        # (ByteArrayPointerFamily emitters + EmitCheck/Runtime checks),
        # never through this golden. Exact explicit allowlist.
        # IPE accounting: the nine ipe-foreign docs (1 positive + 8
        # refusals), admitted through the dedicated foreign/label path
        # (Admission.ipeForeign + Codegen.emitIpe + CompilerAbiCheck IPE
        # rows + IpeCheck), never through this golden. Exact explicit
        # allowlist — any tenth new doc still fails.
        # StablePtrCell accounting: the five stableptrcell docs (1
        # positive + 4 refusals), admitted through ordinary primop
        # admission (StablePtrCellFamily emitters + EmitCheck/Runtime
        # checks), never through this golden. Exact explicit allowlist.
        # SPARK accounting: the three spark-primop docs (1 positive +
        # 2 refusals) are STAGED for the unwired par#/spark#/getSpark#/
        # numSparks# family: runtime seam only (SparkPrimopOps over the
        # existing SparkPool + SparkPrimopCheck pins), no Spec/family/
        # emitter/registration yet, so no admission verdict is claimed
        # through this golden. Exact explicit allowlist.
        # FORK-TWO accounting: the three fork-two docs (1 positive + 2
        # refusals), admitted through ordinary primop admission
        # (ForkFamily emitters + ForkOpsCheck/ForkEmitCheck pins), never
        # through this golden. Exact explicit allowlist.
        # VECINTDIV accounting: the fifteen vecintdiv docs (8 positives
        # + 7 negative shapes) are STAGED for the unwired vector
        # quotRem family: fixture/consumer sources only (pinned-GHC
        # -Wall -Werror typecheck + tag-discrimination proof), no
        # Spec/family/emitter/registration or native/JVM differential
        # yet, so no admission verdict is claimed through this golden.
        # Exact explicit allowlist.
        # TERM-WRAPPER accounting: the ten term docs (tcgetattr/
        # tcsetattr/saved-termios wrapper positives + safety/shape/
        # bogus refusals), admitted through ordinary FFI admission
        # (Admission/Codegen FFI rows + TermTcgetattrWrapperCheck +
        # TermTcsetattrWrapperCheck + TermSavedWrapperCheck), never
        # through this golden. Exact explicit allowlist.
        live_only = (set(self.live_fixtures) - set(self.golden["fixtures"]))
        # S2B-HARNESS-REPAIR (reclassification): the new golden (277
        # fixtures, generated_from 92367ec5) includes all 233 names
        # previously listed live_only. Those 233 are now covered
        # byte-exact by check_compiles(golden, old_live) below (no
        # weakening, no threshold change). The sole live fixture not
        # in the new golden is store/StoreSignalOk.jstg.json, so
        # live_only is exactly that one. Exact coverage preserved:
        # golden (277) + live_only (1) = live (278).
        self.assertEqual(live_only, {
            "store/StoreSignalOk.jstg.json"})
        old_live = {n: v for n, v in self.live_fixtures.items()
                    if n in self.golden["fixtures"]}
        check_compiles(self.golden["fixtures"], old_live)

    def test_raw_sink_opt_in_smoke(self) -> None:
        """Bounded OPT-IN raw-manifest sink: OFF by default, ON writes raw bytes.

        Default OFF: without S2B_RAW_SINK_DIR, compile prints ENTRY/sha only
        and writes nothing. When ON, each ENTRY's raw bytes land in the
        out-dir (sha256 of file == ENTRY sha) and caps fail loud.
        """
        import hashlib
        tiny = Path(tempfile.mkdtemp(prefix="specgen-s2b-sink-", dir="/tmp"))
        self.addCleanup(shutil.rmtree, tiny, True)
        # Two stable fixtures (each compiles to class + link.json in both
        # the base and new goldens, so the smoke holds across the repair).
        for name in ("empty-alts/EABare.jstg.json",
                     "empty-alts/EACase.jstg.json"):
            shutil.copyfile(FIXTURES / name, tiny / Path(name).name)
        # OFF by default: no env var -> no files written, output parses.
        out_off = run_probe(self.classes, "compile", str(tiny))
        parsed_off = parse_compiles(out_off)
        self.assertEqual(len(parsed_off), 2)
        total_entries = sum(len(v["entries"]) for v in parsed_off.values()
                            if "entries" in v)
        self.assertGreaterEqual(total_entries, 2)
        # ON: raw bytes written, shas match ENTRY shas, output identical.
        sink = Path(tempfile.mkdtemp(prefix="specgen-s2b-sinkout-", dir="/tmp"))
        self.addCleanup(shutil.rmtree, sink, True)
        with unittest.mock.patch.dict(os.environ,
                                      {RAW_SINK_DIR_ENV: str(sink)},
                                      clear=False):
            out_on = run_probe(self.classes, "compile", str(tiny))
        parsed_on = parse_compiles(out_on)
        self.assertEqual(parsed_on, parsed_off)
        files = sorted(p for p in sink.iterdir() if p.is_file())
        self.assertEqual(len(files), total_entries)
        want_shas: set[str] = set()
        for v in parsed_on.values():
            if "entries" in v:
                want_shas.update(v["entries"].values())
        for f in files:
            self.assertIn(hashlib.sha256(f.read_bytes()).hexdigest(),
                          want_shas)
        # Cap exceeded fails loud (probe aborts, non-zero exit).
        sink2 = Path(tempfile.mkdtemp(prefix="specgen-s2b-sinkcap-", dir="/tmp"))
        self.addCleanup(shutil.rmtree, sink2, True)
        with unittest.mock.patch.dict(
                os.environ,
                {RAW_SINK_DIR_ENV: str(sink2),
                 RAW_SINK_MAX_FILES_ENV: "1"},
                clear=False):
            with self.assertRaises(AssertionError):
                run_probe(self.classes, "compile", str(tiny))

    def test_generated_corpus_compiles_match_golden(self) -> None:
        check_compiles(self.golden["generated"], self.live_generated)

    def test_sg37_handler_coverage(self) -> None:
        """Every live handler key is reached in tail and non-tail position.

        Measured on a test-only instrumented tree copy: the dispatch call
        site logs (name, position) and the combined corpus (fixtures +
        generated) is compiled with it.
        """
        both = Path(tempfile.mkdtemp(prefix="specgen-s2b-covcorpus-", dir="/tmp"))
        self.addCleanup(shutil.rmtree, both, True)
        for src in sorted(FIXTURES.rglob("*.jstg.json")):
            dest = both / "fixtures" / src.relative_to(FIXTURES)
            dest.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(src, dest)
        for name in self.generated:
            shutil.copyfile(self.corpus_dir / name, both / name)
        self.assertEqual(
            generate_keepalive_coverage(both),
            ["S2bKeepAliveNT.jstg.json", "S2bKeepAliveT.jstg.json"])
        self.assertEqual(
            generate_weak_coverage(both),
            ["S2bWeakAddCNT.jstg.json", "S2bWeakAddCT.jstg.json",
             "S2bWeakDeRefNT.jstg.json", "S2bWeakDeRefT.jstg.json",
             "S2bWeakFinNT.jstg.json", "S2bWeakFinT.jstg.json",
             "S2bWeakMkNT.jstg.json", "S2bWeakMkNoNT.jstg.json",
             "S2bWeakMkNoT.jstg.json", "S2bWeakMkT.jstg.json"])
        self.assertEqual(
            generate_ccs_coverage(both),
            ["S2bCcsClearNT.jstg.json", "S2bCcsClearT.jstg.json"])
        self.assertEqual(
            generate_delay_coverage(both),
            ["S2bDelayNT.jstg.json", "S2bDelayT.jstg.json"])
        self.assertEqual(
            generate_concurrency_coverage(both),
            ["S2bYieldNT.jstg.json", "S2bYieldT.jstg.json"])
        self.assertEqual(
            generate_wait_coverage(both),
            ["S2bWaitReadNT.jstg.json", "S2bWaitReadT.jstg.json",
             "S2bWaitWriteNT.jstg.json", "S2bWaitWriteT.jstg.json"])
        self.assertEqual(
            generate_nand_coverage(both),
            ["S2bNandAddrNT.jstg.json", "S2bNandAddrT.jstg.json",
             "S2bNandArrayNT.jstg.json", "S2bNandArrayT.jstg.json"])
        out = run_probe(self.cov_classes, "compile", str(both))
        hits = parse_hits(out)
        self.assertTrue(hits, "no handler hits observed")
        check_coverage(self.registry_keys, hits)

    def test_sg37_fixtures_alone_red(self) -> None:
        """The arm bites: the committed fixtures alone miss positions."""
        out = run_probe(self.cov_classes, "compile", str(FIXTURES))
        hits = parse_hits(out)
        self.assertTrue(hits, "no handler hits observed")
        with self.assertRaisesRegex(AssertionError, r"takeMVar\#/tail"):
            check_coverage(self.registry_keys, hits)

    def _mutant_tree(self, relpath: str, hunk: str, replacement: str,
                     tag: str) -> tuple[Path, Path]:
        comp, rts = copy_tree(SRC_ROOT, RTS_ROOT, tag)
        self.addCleanup(shutil.rmtree, comp.parent, True)
        target = comp / "ghcjvm" / "compiler" / relpath
        text = target.read_text(encoding="utf-8")
        self.assertIn(hunk, text)
        target.write_text(text.replace(hunk, replacement, 1), encoding="utf-8")
        return comp, rts

    def test_mutant_emitter_move_red(self) -> None:
        """A single-hunk emitter landing (ladd->lsub) breaks the golden naming +#."""
        comp, rts = self._mutant_tree(
            "IntFamily.java",
            'out.put("+#", EmitterSupport.binary(CodeBuilder::ladd));',
            'out.put("+#", EmitterSupport.binary(CodeBuilder::lsub));',
            "mut-emit")
        classes = build_probe(comp, rts, {}, "mut-emit")
        live = parse_emitters(run_probe(classes, "emitters"))
        with self.assertRaisesRegex(AssertionError, r"\+\#"):
            check_emitters(self.golden["emitters"], live)

    def test_mutant_handler_move_red(self) -> None:
        """A single-hunk handler landing (BLOCK->CONTINUE) breaks compiles."""
        comp, rts = self._mutant_tree(
            "MVarFamily.java", "cb.ldc(Abi.BLOCK);", "cb.ldc(Abi.CONTINUE);",
            "mut-handler")
        classes = build_probe(comp, rts, {}, "mut-handler")
        live = parse_compiles(run_probe(classes, "compile", str(self.corpus_dir)))
        with self.assertRaisesRegex(AssertionError, r"S2bTakeT"):
            check_compiles(self.golden["generated"], live)

    def test_mutant_tag_handler_move_red(self) -> None:
        """A single-hunk TagFamily landing (ENTER->RETURN) breaks compiles."""
        comp, rts = self._mutant_tree(
            "TagFamily.java", "cb.ldc(Abi.ENTER);", "cb.ldc(Abi.RETURN);",
            "mut-tag")
        classes = build_probe(comp, rts, {}, "mut-tag")
        live = parse_compiles(run_probe(classes, "compile", str(self.corpus_dir)))
        with self.assertRaisesRegex(AssertionError, r"S2bTagS"):
            check_compiles(self.golden["generated"], live)


# ---------------------------------------------------------------------------
# Golden regeneration (explicit only; never during a test run).
# ---------------------------------------------------------------------------

def build_golden(root: Path) -> dict:
    """Compile the probe against root's tree; collect emitter+compile goldens."""
    compiler_src = root / "jvm" / "compiler" / "src"
    rts_src = root / "jvm" / "rts" / "src"
    fixtures = (root / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
                / "fixtures")
    classes = build_probe(compiler_src, rts_src, {}, "regen")
    emitters = parse_emitters(run_probe(classes, "emitters"))
    fixture_compiles = parse_compiles(run_probe(classes, "compile", str(fixtures)))
    corpus_dir = Path(tempfile.mkdtemp(prefix="specgen-s2b-regen-", dir="/tmp"))
    try:
        generated = generate_corpus(root, corpus_dir)
        if sorted(generated) != EXPECTED_GENERATED:
            raise AssertionError(f"corpus shape drift: {sorted(generated)}")
        generated_compiles = parse_compiles(
            run_probe(classes, "compile", str(corpus_dir)))
    finally:
        shutil.rmtree(corpus_dir, ignore_errors=True)
    return {"emitters": emitters, "fixtures": fixture_compiles,
            "generated": generated_compiles}


def regen_main(argv: list[str]) -> int:
    if len(argv) != 4 or argv[1] != "--regen":
        print("usage: test_spec_gen_s2b.py --regen <tree-root> <base-sha>",
              file=sys.stderr)
        return 2
    root = Path(argv[2]).resolve()
    golden = {"generated_from": argv[3],
              "note": "S2b class-bytes golden: Primops emitters + JSTG compiles. "
                      "Regenerate only as a reviewed oracle change.",
              **build_golden(root)}
    GOLDEN.write_text(json.dumps(golden, indent=2, sort_keys=True) + "\n",
                      encoding="utf-8")
    print(f"wrote {GOLDEN}: {len(golden['emitters'])} emitters, "
          f"{len(golden['fixtures'])} fixtures, {len(golden['generated'])} generated")
    return 0


if __name__ == "__main__":
    if len(sys.argv) > 1 and sys.argv[1] == "--regen":
        sys.exit(regen_main(sys.argv))
    unittest.main()
