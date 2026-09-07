#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lower every golden-bundle export. §4a: the corpus is the fixture.

Walks ``export`` records in ``patches/ghc/corpus/observed/bundle.txt``.
An export that cannot be lowered is named. A form R4.1 does not admit
is a typed refusal (the rule is in the message). A crash is a failure.
"""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
BACKEND = HERE.parent
sys.path.insert(0, str(BACKEND))
sys.path.insert(0, str(ROOT / "patches" / "ghc" / "jstg"))

import canonical  # noqa: E402
from lowering.ir import (  # noqa: E402
    App,
    Binding,
    Case,
    JoinBinder,
    Jump,
    Lit,
    OpApply,
    OpUnbox,
    Refusal,
    Ret,
    SlotRef,
    Unbox,
)
from lowering.lower import lower  # noqa: E402

FROZEN = "ab" * 32
BUNDLE = ROOT / "patches" / "ghc" / "corpus" / "observed" / "bundle.txt"


def _exports() -> tuple[str, ...]:
    text = BUNDLE.read_text(encoding="utf-8")
    b = canonical.parse(text)
    return tuple(fields[0] for kind, fields in b.records if kind == "export")


def _add_prim() -> Binding:
    """C1Prim-stg.txt:11–36. Source: d +## x +## int2Double# (i +# n)."""
    return Binding(
        identity="C1Prim.addPrim",
        source_arity=4,
        slots=("i", "d", "ds", "ds1"),
        body=Unbox(
            "I#", "ds", "n",
            Unbox(
                "D#", "ds1", "x",
                Case(
                    App("+#", (SlotRef("i"), SlotRef("n"))),
                    (("__DEFAULT",
                      Case(
                          App("int2Double#", (SlotRef("sat_i"),)),
                          (("__DEFAULT",
                            Case(
                                App("+##", (SlotRef("d"), SlotRef("x"))),
                                (("__DEFAULT",
                                  Case(
                                      App("+##", (SlotRef("dx"), SlotRef("f"))),
                                      (("__DEFAULT",
                                        App("D#", (SlotRef("r"),))),),
                                      bound="r",
                                  )),),
                                bound="dx",
                            )),),
                          bound="f",
                      )),),
                    bound="sat_i",
                ),
            ),
        ),
    )


def _swap_tup() -> Binding:
    return Binding(
        identity="C5Unar.swapTup",
        source_arity=1,
        slots=("us0", "us1"),
        body=App("(#,#)", (SlotRef("us0"), SlotRef("us1"))),
    )


def _pick_sum() -> Binding:
    """C5Unar-stg.txt:21–28, including inner case word2Int# of cst_sum."""
    return Binding(
        identity="C5Unar.pickSum",
        source_arity=1,
        slots=("us0", "us1"),
        body=Case(
            "us0",
            (
                ("__DEFAULT",
                 Case(
                     App("word2Int#", (SlotRef("us1"),)),
                     (("__DEFAULT", SlotRef("cst_sum")),),
                     bound="cst_sum",
                 )),
                ("2#", Lit("0#")),
            ),
            bound="tag",
        ),
    )


def _nil() -> Binding:
    return Binding(
        identity="C2Data.Nil",
        slots=(),
        body=App("C2Data.Nil", ()),
    )


def _one() -> Binding:
    return Binding(
        identity="C2Data.One",
        slots=("eta",),
        body=Case(
            "eta",
            (("__DEFAULT", App("C2Data.One", (SlotRef("eta"),))),),
            bound="eta",
        ),
    )


def _cons() -> Binding:
    return Binding(
        identity="C2Data.Cons",
        slots=("eta", "eta1"),
        body=App("C2Data.Cons", (SlotRef("eta"), SlotRef("eta1"))),
    )


def _t() -> Binding:
    return Binding(
        identity="C2Data.T",
        slots=(),
        body=App("C2Data.T", ()),
    )


def _size() -> Binding:
    return Binding(
        identity="C2Data.size",
        slots=("ds",),
        body=App("GHC.Internal.Num.+", (SlotRef("ds"), SlotRef("ds"))),
    )


def _capture() -> Binding:
    return Binding(
        identity="C3Clos.capture",
        slots=("x", "y"),
        body=App("GHC.Internal.Num.+", (SlotRef("x"), SlotRef("y"))),
    )


def _use_pap() -> Binding:
    return Binding(
        identity="C3Clos.usePap",
        slots=(),
        body=App("apply2", ()),
    )


def _fac() -> Binding:
    return Binding(
        identity="C4Rec.fac",
        slots=("ds",),
        body=Unbox(
            "I#", "ds", "ds1",
            Case(
                "ds1",
                (
                    ("__DEFAULT",
                     App("GHC.Internal.Num.*", (SlotRef("ds"), SlotRef("ds")))),
                    ("0#", App("I#", (Lit("1#"),))),
                ),
            ),
        ),
    )


def _ones() -> Binding:
    return Binding(
        identity="C4Rec.ones",
        slots=(),
        body=App(":", (SlotRef("ones1"), SlotRef("ones"))),
    )


def _parity() -> Binding:
    odd = JoinBinder("odd", ("k",), App("GHC.Internal.Classes.==", (SlotRef("k"),)))
    even = JoinBinder("even", ("k",), Jump("odd", (SlotRef("k"),)))
    return Binding(
        identity="C4Rec.parity",
        slots=("n",),
        body=Jump("even", (SlotRef("n"),)),
        joins=(odd, even),
    )


def _mix() -> Binding:
    return Binding(
        identity="C6Xmod.mix",
        slots=("t",),
        body=App("C1Prim.addPrim", (SlotRef("t"),)),
    )


def _inspect() -> Binding:
    return Binding(
        identity="C7Reject.inspect",
        slots=("x",),
        body=App("unpackClosure#", (SlotRef("x"),)),
    )


BINDINGS: dict[str, Binding] = {
    "C1Prim.addPrim": _add_prim(),
    "C2Data.Cons": _cons(),
    "C2Data.Nil": _nil(),
    "C2Data.One": _one(),
    "C2Data.T": _t(),
    "C2Data.size": _size(),
    "C3Clos.capture": _capture(),
    "C3Clos.usePap": _use_pap(),
    "C4Rec.fac": _fac(),
    "C4Rec.ones": _ones(),
    "C4Rec.parity": _parity(),
    "C5Unar.pickSum": _pick_sum(),
    "C5Unar.swapTup": _swap_tup(),
    "C6Xmod.mix": _mix(),
    "C7Reject.inspect": _inspect(),
}

MUST_LOWER = frozenset({
    "C1Prim.addPrim",
    "C5Unar.pickSum",
    "C5Unar.swapTup",
})


class CorpusLowerTests(unittest.TestCase):
    def test_the_bundle_has_fifteen_exports(self) -> None:
        xs = _exports()
        self.assertEqual(len(xs), 15, xs)
        self.assertEqual(set(xs), set(BINDINGS), "binding table drifted from bundle")

    def test_every_golden_export_lowers_or_refuses_by_rule(self) -> None:
        """Any export that cannot be lowered is named here, not skipped."""
        crashes: list[str] = []
        unnamed: list[str] = []
        lowered: list[str] = []
        refused: list[str] = []
        for ident in _exports():
            b = BINDINGS[ident]
            try:
                block = lower(b, FROZEN)
            except Refusal as exc:
                msg = str(exc)
                refused.append(f"{ident}: {msg}")
                if ident in MUST_LOWER:
                    unnamed.append(f"{ident} should lower, refused: {msg}")
                elif ident == "C7Reject.inspect":
                    if "denied" not in msg and "R5.1" not in msg:
                        unnamed.append(f"{ident} refusal does not name R5.1: {msg}")
                elif "unclassified-stg-form" not in msg and "denied" not in msg:
                    unnamed.append(f"{ident} refusal names no rule: {msg}")
                continue
            except Exception as exc:
                crashes.append(f"{ident}: {type(exc).__name__}: {exc}")
                continue
            lowered.append(ident)
            if ident == "C1Prim.addPrim":
                forms = [
                    op.form for op in block.body
                    if isinstance(op, (OpApply, OpUnbox))
                ]
                self.assertEqual(
                    forms, ["I#", "D#", "+#", "int2Double#", "+##", "+##", "D#"],
                    forms,
                )
        self.assertEqual(
            crashes, [],
            "exports crashed (not a typed refusal):\n  " + "\n  ".join(crashes),
        )
        self.assertEqual(
            unnamed, [],
            "exports not lowered and not a named-rule refusal:\n  "
            + "\n  ".join(unnamed),
        )
        missing = sorted(MUST_LOWER - set(lowered))
        self.assertEqual(
            missing, [],
            "corpus-reachable exports did not lower:\n  " + "\n  ".join(missing)
            + "\nrefused:\n  " + "\n  ".join(refused),
        )


if __name__ == "__main__":
    unittest.main()
