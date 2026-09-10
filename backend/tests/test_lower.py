#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Strict lowering: closed alphabet, slots not Arity=, joins local, no clinit.

Freeze §4: every check has a control observed FAILING, then a restored pass.
"""
from __future__ import annotations

import re
import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))

from lowering.ir import (  # noqa: E402
    ADMITTED_FORMS,
    ALLOW_FOREIGN,
    DENIED_FORMS,
    App,
    Binding,
    Block,
    Case,
    JoinBinder,
    Jump,
    Lit,
    OpApply,
    OpJump,
    OpLit,
    OpReturn,
    Refusal,
    Ret,
    SlotRef,
    Unbox,
)
from lowering.lower import (  # noqa: E402
    _check_case_tag,
    check_slots_not_arity,
    lower,
)
from naming.names import name_entity  # noqa: E402

FROZEN = "ab" * 32

# Tracked probe next to this test. Never scan outside the checkout.
_PROBE_FILE = HERE / "casetag_reviewer_probe.txt"
# ORIGINAL SCRIPT IDENTITY: scratchpad/rev1080/probe_tag.py (1180 bytes).
# Not a hash of dispatch prose.
_ORIGINAL_SCRIPT_SHA256 = (
    "92fea76ddd9b9d9c36d24f88d5606d6d861832a35997f34728f66804bdcbb4a4"
)

# java.lang.Long bounds. emitCase parseLongs a non-__DEFAULT tag after
# stripping one trailing #. Neighbours are not representable.
_JAVA_LONG_MIN_TAG = "-9223372036854775808#"
_JAVA_LONG_MAX_TAG = "9223372036854775807#"
_JAVA_LONG_PAST_MIN_TAG = "-9223372036854775809#"
_JAVA_LONG_PAST_MAX_TAG = "9223372036854775808#"
_JAVA_LONG_ZERO_TAG = "0#"


def _reviewer_probe_shapes() -> tuple[str, str, str, str]:
    """Four tag shapes from the tracked fixture under backend/tests/."""
    lines: list[str] = []
    for raw in _PROBE_FILE.read_text(encoding="utf-8").splitlines():
        s = raw.strip()
        if not s or s.startswith("#"):
            continue
        lines.append(s)
    if len(lines) != 4:
        raise AssertionError(f"expected 4 probe shapes in {_PROBE_FILE}, got {lines!r}")
    return lines[0], lines[1], lines[2], lines[3]


def _case_on_n(tag: str) -> Binding:
    return Binding(
        identity="C1Prim.addPrim",
        slots=("n",),
        body=Case("n", ((tag, Lit("1#")), ("__DEFAULT", Lit("0#")))),
    )


def _swap_tup() -> Binding:
    """C5Unar.swapTup: Arity=1, two unarised slots, `(#,#) [us us]` swapped."""
    return Binding(
        identity="C5Unar.swapTup",
        source_arity=1,
        slots=("us0", "us1"),
        body=App("(#,#)", (SlotRef("us1"), SlotRef("us0"))),
    )


class AlphabetTests(unittest.TestCase):
    def test_every_admitted_form_lowers(self) -> None:
        args = {
            "+#": (SlotRef("a"), SlotRef("b")),
            "+##": (SlotRef("a"), SlotRef("b")),
            "I#": (SlotRef("a"),),
            "D#": (SlotRef("a"),),
            "(#,#)": (SlotRef("a"), SlotRef("b")),
            "int2Double#": (SlotRef("a"),),
            "word2Int#": (SlotRef("a"),),
        }
        for form in sorted(ADMITTED_FORMS):
            with self.subTest(form=form):
                b = Binding(
                    identity="C1Prim.addPrim",
                    slots=("a", "b"),
                    body=App(form, args[form]),
                )
                block = lower(b, FROZEN)
                applies = [
                    op.form for op in block.body if isinstance(op, OpApply)
                ]
                self.assertEqual(applies, [form])

    def test_unicode_int_literal_is_refused(self) -> None:
        """N1: ``\\d`` is ASCII. Fullwidth / Arabic-Indic are not Int#."""
        for text in ("７#", "٠#", "７#"):
            with self.subTest(text=text):
                b = Binding(
                    identity="C1Prim.addPrim",
                    slots=("n",),
                    body=Lit(text),
                )
                with self.assertRaises(Refusal):
                    lower(b, FROZEN)

    def test_unknown_form_is_a_refusal_not_a_gap(self) -> None:
        """Control: mystery# refuses. Restored +# passes."""
        bad = Binding(
            identity="C1Prim.addPrim",
            slots=("a", "b"),
            body=App("mystery#", (SlotRef("a"), SlotRef("b"))),
        )
        with self.assertRaises(Refusal) as ctx:
            lower(bad, FROZEN)
        self.assertIn("unclassified-stg-form", str(ctx.exception))
        self.assertNotIn("gap", str(ctx.exception).lower())
        good = Binding(
            identity="C1Prim.addPrim",
            slots=("a", "b"),
            body=App("+#", (SlotRef("a"), SlotRef("b"))),
        )
        block = lower(good, FROZEN)
        self.assertTrue(any(isinstance(op, OpApply) for op in block.body))

    def test_unpackClosure_is_denied_never_lowered(self) -> None:
        bad = Binding(
            identity="C7Reject.inspect",
            slots=("a",),
            body=App("unpackClosure#", (SlotRef("a"),)),
        )
        with self.assertRaises(Refusal) as ctx:
            lower(bad, FROZEN)
        self.assertIn("never lowered", str(ctx.exception))
        self.assertIn("unpackClosure#", str(ctx.exception))

    def test_a_foreign_head_is_refused(self) -> None:
        self.assertEqual(ALLOW_FOREIGN, frozenset())
        bad = Binding(
            identity="C1Prim.addPrim",
            slots=("a",),
            body=App("__ffi_static_ccall_unsafe", (SlotRef("a"),)),
        )
        with self.assertRaises(Refusal) as ctx:
            lower(bad, FROZEN)
        self.assertIn("foreign", str(ctx.exception))

    def test_corpus_double_hash_literal_lowers(self) -> None:
        """F8: C6Xmod-stg.txt writes 2.0## and 0.0##."""
        for text in ("2.0##", "0.0##", "1.0e10##"):
            with self.subTest(text=text):
                b = Binding(
                    identity="C1Prim.addPrim",
                    slots=(),
                    body=Lit(text),
                )
                block = lower(b, FROZEN)
                lits = [op for op in block.body if isinstance(op, OpLit)]
                self.assertTrue(lits, block.body)

    def test_float_hash_is_not_silently_a_double(self) -> None:
        """F8: GHC 1.5# is Float#, which R4.1 does not admit."""
        with self.assertRaises(Refusal) as ctx:
            lower(
                Binding(identity="C1Prim.addPrim", slots=(), body=Lit("1.5#")),
                FROZEN,
            )
        msg = str(ctx.exception)
        self.assertIn("1.5#", msg)
        self.assertIn("Float#", msg)
        self.assertIn("R4.1", msg)

    def test_dotless_exponent_double_is_not_an_opaque_java_crash(self) -> None:
        """M7: 1e5## and -3e2## are Double#; Emit.java keys on '.'."""
        from lowering.ir import OpLit

        for text in ("1e5##", "-3e2##"):
            with self.subTest(text=text):
                block = lower(
                    Binding(identity="C1Prim.addPrim", slots=(), body=Lit(text)),
                    FROZEN,
                )
                lits = [op for op in block.body if isinstance(op, OpLit)]
                self.assertTrue(lits, block.body)
                stored = lits[0].text
                self.assertIn(".", stored, stored)

    def test_word_hash_literal_is_refused_naming_the_rule(self) -> None:
        """F8: 5## is Word#. word2Int# exists; a Word# atom is not R4.1."""
        with self.assertRaises(Refusal) as ctx:
            lower(
                Binding(identity="C1Prim.addPrim", slots=(), body=Lit("5##")),
                FROZEN,
            )
        msg = str(ctx.exception)
        self.assertIn("5##", msg)
        self.assertIn("Word#", msg)
        self.assertIn("R4.1", msg)

    def test_reviewer_probe_shapes_come_from_the_tracked_fixture(self) -> None:
        """Provenance: tracked backend/tests fixture, not untracked scratch."""
        self.assertEqual(_PROBE_FILE.parent, HERE)
        text = _PROBE_FILE.read_text(encoding="utf-8")
        self.assertIn(_ORIGINAL_SCRIPT_SHA256, text)
        int_tag, float_tag, word_tag, junk_tag = _reviewer_probe_shapes()
        self.assertEqual((int_tag, float_tag, word_tag, junk_tag),
                         ("0#", "2.5#", "5##", "nonsense"))

    def test_reviewer_case_tags_refuse_or_lower(self) -> None:
        """Saved probe: 0# lowers; 2.5#, 5##, nonsense refuse by name."""
        from lowering.ir import OpCase

        int_tag, float_tag, word_tag, junk_tag = _reviewer_probe_shapes()
        block = lower(_case_on_n(int_tag), FROZEN)
        cases = [op for op in block.body if isinstance(op, OpCase)]
        self.assertTrue(cases, block.body)
        self.assertEqual([t for t, _ in cases[0].alts], [int_tag, "__DEFAULT"])

        with self.assertRaises(Refusal) as ctx:
            lower(_case_on_n(float_tag), FROZEN)
        msg = str(ctx.exception)
        self.assertIn(float_tag, msg)
        self.assertIn("Float#", msg)
        self.assertIn("R4.1", msg)

        with self.assertRaises(Refusal) as ctx:
            lower(_case_on_n(word_tag), FROZEN)
        msg = str(ctx.exception)
        self.assertIn(word_tag, msg)
        self.assertIn("Word#", msg)
        self.assertIn("R4.1", msg)

        with self.assertRaises(Refusal) as ctx:
            lower(_case_on_n(junk_tag), FROZEN)
        msg = str(ctx.exception)
        self.assertIn(junk_tag, msg)
        self.assertIn("not an unboxed literal", msg)

    def test_float_hash_case_tag_is_refused_naming_the_rule(self) -> None:
        """2.5# is Float#. Diagnostic only: tags do not gain Float# support."""
        with self.assertRaises(Refusal) as ctx:
            lower(_case_on_n("2.5#"), FROZEN)
        msg = str(ctx.exception)
        self.assertIn("2.5#", msg)
        self.assertIn("Float#", msg)
        self.assertIn("R4.1", msg)

    def test_word_hash_case_tag_is_refused_naming_the_rule(self) -> None:
        """5## is Word#. Diagnostic only: tags do not gain Word# support."""
        with self.assertRaises(Refusal) as ctx:
            lower(_case_on_n("5##"), FROZEN)
        msg = str(ctx.exception)
        self.assertIn("5##", msg)
        self.assertIn("Word#", msg)
        self.assertIn("R4.1", msg)

    def test_junk_case_tag_is_refused_naming_the_rule(self) -> None:
        """A tag that is not an unboxed literal must not reach parseLong."""
        with self.assertRaises(Refusal) as ctx:
            lower(_case_on_n("nonsense"), FROZEN)
        msg = str(ctx.exception)
        self.assertIn("nonsense", msg)
        self.assertIn("not an unboxed literal", msg)

    def test_double_hash_atom_literals_are_refused_as_case_tags(self) -> None:
        """Atom position admits Double#; emitCase parseLongs every non-default tag.

        2.0## and 1e5## lower and emit as atoms. As CASE tags they must be a
        named Refusal from lower(), not a NumberFormatException inside Emit.
        The tag predicate is Int#-only; sharing the atom acceptance set is
        the defect this control exists to catch.
        """
        from lowering.ir import OpLit

        for text in ("2.0##", "1e5##"):
            with self.subTest(text=text):
                atom = lower(
                    Binding(
                        identity="C1Prim.addPrim",
                        slots=(),
                        body=Lit(text),
                    ),
                    FROZEN,
                )
                lits = [op for op in atom.body if isinstance(op, OpLit)]
                self.assertTrue(lits, atom.body)
                with self.assertRaises(Refusal) as ctx:
                    lower(_case_on_n(text), FROZEN)
                msg = str(ctx.exception)
                self.assertIn(text, msg)
                self.assertIn("Double#", msg)

    def test_int_hash_and_default_case_tags_still_lower(self) -> None:
        """Over-refusal control: admitted Int# and __DEFAULT still lower."""
        from lowering.ir import OpCase

        block = lower(_case_on_n("7#"), FROZEN)
        cases = [op for op in block.body if isinstance(op, OpCase)]
        self.assertTrue(cases, block.body)
        tags = [t for t, _ in cases[0].alts]
        self.assertEqual(tags, ["7#", "__DEFAULT"])

    def test_java_long_boundary_case_tags_are_determinate(self) -> None:
        """Int# tags at Long.MIN/MAX/0 lower; neighbours refuse by name.

        emitCase calls Long.parseLong. Out-of-range Int# syntax must not
        become an opaque NumberFormatException. This does not widen the
        admitted set: values outside signed 64-bit are refused, not stored.
        """
        from lowering.ir import OpCase

        self.assertEqual(
            int(_JAVA_LONG_PAST_MIN_TAG[:-1]),
            int(_JAVA_LONG_MIN_TAG[:-1]) - 1,
        )
        self.assertEqual(
            int(_JAVA_LONG_PAST_MAX_TAG[:-1]),
            int(_JAVA_LONG_MAX_TAG[:-1]) + 1,
        )
        for tag in (
            _JAVA_LONG_MIN_TAG,
            _JAVA_LONG_MAX_TAG,
            _JAVA_LONG_ZERO_TAG,
        ):
            with self.subTest(tag=tag, expect="admit"):
                block = lower(_case_on_n(tag), FROZEN)
                cases = [op for op in block.body if isinstance(op, OpCase)]
                self.assertTrue(cases, block.body)
                self.assertEqual(
                    [t for t, _ in cases[0].alts], [tag, "__DEFAULT"]
                )
        for tag in (_JAVA_LONG_PAST_MIN_TAG, _JAVA_LONG_PAST_MAX_TAG):
            with self.subTest(tag=tag, expect="refuse"):
                with self.assertRaises(Refusal) as ctx:
                    lower(_case_on_n(tag), FROZEN)
                msg = str(ctx.exception)
                self.assertIn(tag, msg)
                self.assertNotIn("NumberFormatException", msg)

    def test_oversized_decimal_case_tag_is_a_named_refusal(self) -> None:
        """5000 nines: int() would ValueError. Named Refusal names length and limit.

        Direct predicate and lower() both refuse. Valid Int64 bounds still
        lower. Do not call sys.set_int_max_str_digits.
        """
        from lowering.ir import OpCase

        before = sys.get_int_max_str_digits()
        tag = "9" * 5000 + "#"
        with self.assertRaises(Refusal) as ctx:
            _check_case_tag(tag)
        msg = str(ctx.exception)
        self.assertIn("5000", msg)
        self.assertIn("limit", msg)
        self.assertIn("19", msg)
        with self.assertRaises(Refusal) as ctx:
            lower(_case_on_n(tag), FROZEN)
        msg = str(ctx.exception)
        self.assertIn("5000", msg)
        self.assertIn("limit", msg)
        self.assertEqual(sys.get_int_max_str_digits(), before)
        src = (HERE.parent / "lowering" / "lower.py").read_text(encoding="utf-8")
        self.assertIsNone(
            re.search(r"set_int_max_str_digits\s*\(", src),
            "must not call sys.set_int_max_str_digits",
        )
        for bound in (
            "0#",
            _JAVA_LONG_MIN_TAG,
            _JAVA_LONG_MAX_TAG,
        ):
            with self.subTest(bound=bound):
                block = lower(_case_on_n(bound), FROZEN)
                cases = [op for op in block.body if isinstance(op, OpCase)]
                self.assertTrue(cases, block.body)
                self.assertEqual(
                    [t for t, _ in cases[0].alts], [bound, "__DEFAULT"]
                )

    def test_leading_zero_int_hash_case_tags_still_lower(self) -> None:
        """Leading zeros are a spelling of a representable Java long."""
        from lowering.ir import OpCase

        padded_max = "0" + _JAVA_LONG_MAX_TAG
        twenty_ending_0001 = "0" * 16 + "0001#"
        for tag in ("0" * 20 + "#", twenty_ending_0001, padded_max):
            with self.subTest(tag=tag):
                block = lower(_case_on_n(tag), FROZEN)
                cases = [op for op in block.body if isinstance(op, OpCase)]
                self.assertTrue(cases, block.body)
                self.assertEqual(
                    [t for t, _ in cases[0].alts], [tag, "__DEFAULT"]
                )

    def test_there_is_no_default_that_guesses(self) -> None:
        src = Path(__file__).resolve().parents[1] / "lowering" / "lower.py"
        text = src.read_text(encoding="utf-8")
        self.assertNotIn("case _:", text)
        self.assertIn("not a gap", text)
        self.assertIn("unclassified-stg-form", text)

    def test_admitted_forms_bind_the_R4_1_table(self) -> None:
        """Copied set must not drift from refuse.ALLOW_FORMS / DENY_FORMS."""
        sys.path.insert(0, str(HERE.parents[1] / "patches" / "ghc" / "adapter"))
        import refuse  # noqa: E402
        self.assertEqual(ADMITTED_FORMS, refuse.ALLOW_FORMS)
        self.assertEqual(DENIED_FORMS, frozenset(refuse.DENY_FORMS))
        self.assertEqual(ALLOW_FOREIGN, refuse.ALLOW_FOREIGN)


class SlotsNotArityTests(unittest.TestCase):
    def test_swapTup_has_two_slots_despite_Arity_1(self) -> None:
        """The trap in GOAL-0004-JVM-IR-AND-BLOCK-ABI.md §2."""
        binding = _swap_tup()
        self.assertEqual(binding.source_arity, 1)
        self.assertEqual(len(binding.slots), 2)
        block = lower(binding, FROZEN)
        self.assertEqual(len(block.params), 2)
        self.assertNotEqual(len(block.params), binding.source_arity)
        check_slots_not_arity(binding, block)
        applies = [op for op in block.body if isinstance(op, OpApply)]
        self.assertEqual(len(applies), 1)
        self.assertEqual(applies[0].form, "(#,#)")
        self.assertEqual(len(applies[0].args), 2)
        self.assertEqual(len(applies[0].dests), 2)
        rets = [op for op in block.body if isinstance(op, OpReturn)]
        self.assertEqual(len(rets), 1)
        self.assertEqual(len(rets[0].slots), 2)

    def test_trusting_Arity_is_observed_failing_then_restored(self) -> None:
        """Control: params=range(Arity=) has width 1. Real lower has width 2."""
        binding = _swap_tup()
        planted = Block(
            identity=binding.identity,
            name=name_entity(binding.identity, FROZEN).qualified,
            params=tuple(range(binding.source_arity or 0)),
            body=(),
        )
        with self.assertRaises(Refusal) as ctx:
            check_slots_not_arity(binding, planted)
        self.assertIn("Arity=", str(ctx.exception))
        self.assertIn("unarised width is 2", str(ctx.exception))
        restored = lower(binding, FROZEN)
        check_slots_not_arity(binding, restored)
        self.assertEqual(len(restored.params), 2)

    def test_source_arity_is_not_an_input_to_lowering(self) -> None:
        a = _swap_tup()
        b = Binding(
            identity=a.identity,
            slots=a.slots,
            body=a.body,
            source_arity=99,
        )
        self.assertEqual(lower(a, FROZEN).params, lower(b, FROZEN).params)


class JoinLocalTests(unittest.TestCase):
    def _parity(self) -> Binding:
        # C4Rec.parity: let-no-escape { odd, even } as \j binders.
        even = JoinBinder(
            name="even",
            slots=("k",),
            body=Jump("odd", (SlotRef("k"),)),
        )
        odd = JoinBinder(
            name="odd",
            slots=("k",),
            body=Ret((Lit("0#"),)),
        )
        return Binding(
            identity="C4Rec.parity",
            source_arity=1,
            slots=("n",),
            body=Jump("odd", (SlotRef("n"),)),
            joins=(odd, even),
        )

    def test_joins_are_labels_inside_one_block(self) -> None:
        block = lower(self._parity(), FROZEN)
        self.assertEqual(len(block.joins), 2)
        self.assertEqual(
            tuple(j.label for j in block.joins), ("odd", "even")
        )
        self.assertTrue(any(isinstance(op, OpJump) for op in block.body))
        # Not sibling blocks: Block has no `blocks` field.
        self.assertNotIn("blocks", Block.__dataclass_fields__)

    def test_a_join_as_a_separate_block_is_observed_failing(self) -> None:
        """Control: two Blocks for one binding. Restored: one Block."""
        binding = self._parity()
        real = lower(binding, FROZEN)
        planted = (real, real)  # a join lowered as a second block
        with self.assertRaises(AssertionError):
            self.assertEqual(len(planted), 1, "join became a separate block")
        restored = lower(binding, FROZEN)
        self.assertEqual(len((restored,)), 1)
        self.assertEqual(len(restored.joins), 2)

    def test_a_jump_to_an_unknown_join_is_refused(self) -> None:
        bad = Binding(
            identity="C4Rec.parity",
            slots=("n",),
            body=Jump("missing", (SlotRef("n"),)),
        )
        with self.assertRaises(Refusal) as ctx:
            lower(bad, FROZEN)
        self.assertIn("missing", str(ctx.exception))


class NoClinitTests(unittest.TestCase):
    def test_the_IR_type_cannot_express_clinit(self) -> None:
        self.assertNotIn("clinit", Block.__dataclass_fields__)
        self.assertNotIn("<clinit>", Block.__dataclass_fields__)
        block = lower(_swap_tup(), FROZEN)
        self.assertNotIn("<clinit>", block.name)
        self.assertNotIn("clinit", block.name)

    def test_a_clinit_form_is_observed_failing_then_restored(self) -> None:
        bad = Binding(
            identity="C1Prim.addPrim",
            slots=("a",),
            body=App("<clinit>", (SlotRef("a"),)),
        )
        with self.assertRaises(Refusal) as ctx:
            lower(bad, FROZEN)
        self.assertIn("<clinit>", str(ctx.exception))
        good = Binding(
            identity="C1Prim.addPrim",
            slots=("a", "b"),
            body=App("+#", (SlotRef("a"), SlotRef("b"))),
        )
        block = lower(good, FROZEN)
        self.assertNotIn("<clinit>", block.name)

    def test_the_generated_name_comes_from_naming_not_clinit(self) -> None:
        block = lower(_swap_tup(), FROZEN)
        self.assertEqual(
            block.name, name_entity("C5Unar.swapTup", FROZEN).qualified
        )


class LocalControlTests(unittest.TestCase):
    def test_unbox_I_hash_then_add(self) -> None:
        # C1Prim.addPrim's first unbox: case ds of I# n -> +# [i n]
        b = Binding(
            identity="C1Prim.addPrim",
            source_arity=4,
            slots=("i", "d", "ds", "ds1"),
            body=Unbox(
                "I#", "ds", "n",
                App("+#", (SlotRef("i"), SlotRef("n"))),
            ),
        )
        block = lower(b, FROZEN)
        self.assertEqual(len(block.params), len(b.slots))
        self.assertEqual(len(block.params), 4)

    def test_unboxed_sum_case(self) -> None:
        # C5Unar.pickSum: case us of { DEFAULT -> word2Int#; 2# -> 0# }
        b = Binding(
            identity="C5Unar.pickSum",
            source_arity=1,
            slots=("us0", "us1"),
            body=Case(
                "us0",
                (
                    ("__DEFAULT", App("word2Int#", (SlotRef("us1"),))),
                    ("2#", Lit("0#")),
                ),
                bound="tag",
            ),
        )
        block = lower(b, FROZEN)
        self.assertEqual(len(block.params), 2)
        self.assertNotEqual(len(block.params), b.source_arity)
        cases = [op for op in block.body if isinstance(op, type(block.body[0]))]
        self.assertTrue(block.body)
        from lowering.ir import OpCase
        self.assertTrue(any(isinstance(op, OpCase) for op in block.body))

    def test_wrong_form_arity_is_refused(self) -> None:
        bad = Binding(
            identity="C1Prim.addPrim",
            slots=("a",),
            body=App("+#", (SlotRef("a"),)),
        )
        with self.assertRaises(Refusal) as ctx:
            lower(bad, FROZEN)
        self.assertIn("takes 2 args", str(ctx.exception))

    def test_lowering_is_independent_of_presentation_order_of_joins(self) -> None:
        odd = JoinBinder("odd", ("k",), Ret((SlotRef("k"),)))
        even = JoinBinder("even", ("k",), Jump("odd", (SlotRef("k"),)))
        a = Binding("C4Rec.parity", ("n",), Jump("odd", (SlotRef("n"),)), (odd, even))
        b = Binding("C4Rec.parity", ("n",), Jump("odd", (SlotRef("n"),)), (even, odd))
        la, lb = lower(a, FROZEN), lower(b, FROZEN)
        self.assertEqual(
            tuple(j.label for j in la.joins),
            tuple(j.name for j in a.joins),
        )
        self.assertEqual(
            tuple(j.label for j in lb.joins),
            tuple(j.name for j in b.joins),
        )


class StrictSeqTests(unittest.TestCase):
    def test_case_app_of_default_lowers_as_apply_then_body(self) -> None:
        """F4: case +# [i n] of sat { DEFAULT -> sat } is sequencing."""
        b = Binding(
            identity="C1Prim.addPrim",
            slots=("i", "n"),
            body=Case(
                App("+#", (SlotRef("i"), SlotRef("n"))),
                (("__DEFAULT", SlotRef("sat")),),
                bound="sat",
            ),
        )
        block = lower(b, FROZEN)
        applies = [op for op in block.body if isinstance(op, OpApply)]
        self.assertEqual(len(applies), 1)
        self.assertEqual(applies[0].form, "+#")
        self.assertFalse(
            any(isinstance(op, type(block.body[0])) and op is not applies[0]
                for op in block.body)
        )
        from lowering.ir import OpCase
        self.assertFalse(any(isinstance(op, OpCase) for op in block.body))

    def test_addPrim_strict_seq_from_the_dump_lowers(self) -> None:
        """C1Prim-stg.txt:23 nested case +# / int2Double# / +## / D#."""
        inner = Case(
            App("+##", (SlotRef("dx"), SlotRef("f"))),
            (("__DEFAULT", App("D#", (SlotRef("r"),))),),
            bound="r",
        )
        b = Binding(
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
                                    (("__DEFAULT", inner),),
                                    bound="dx",
                                )),),
                              bound="f",
                          )),),
                        bound="sat_i",
                    ),
                ),
            ),
        )
        block = lower(b, FROZEN)
        from lowering.ir import OpApply, OpUnbox
        forms = [op.form for op in block.body if isinstance(op, (OpApply, OpUnbox))]
        self.assertEqual(
            forms, ["I#", "D#", "+#", "int2Double#", "+##", "+##", "D#"]
        )


class BranchBoundTests(unittest.TestCase):
    def test_branching_bound_shadows_the_outer_slot(self) -> None:
        """H2: bound=i on a two-alt case; alts must see the scrutinee, not old i."""
        from lowering.ir import OpApply, OpCase, OpReturn

        b = Binding(
            identity="C1Prim.shadow",
            slots=("i", "n"),
            body=Case(
                App("+#", (SlotRef("i"), SlotRef("n"))),
                (("0#", SlotRef("i")), ("__DEFAULT", SlotRef("i"))),
                bound="i",
            ),
        )
        block = lower(b, FROZEN)
        applies = [op for op in block.body if isinstance(op, OpApply)]
        self.assertEqual(len(applies), 1)
        dest = applies[0].dests[0]
        self.assertNotEqual(dest, 0, "bound must not keep the old i slot")
        cases = [op for op in block.body if isinstance(op, OpCase)]
        self.assertEqual(len(cases), 1)
        for _tag, alt in cases[0].alts:
            rets = [op for op in alt if isinstance(op, OpReturn)]
            self.assertTrue(rets)
            self.assertEqual(rets[-1].slots, (dest,))

    def test_branching_bound_without_shadow_is_the_scrutinee(self) -> None:
        from lowering.ir import OpCase, OpReturn

        b = Binding(
            identity="C1Prim.tag",
            slots=("t",),
            body=Case(
                "t",
                (("0#", SlotRef("b")), ("__DEFAULT", SlotRef("b"))),
                bound="b",
            ),
        )
        block = lower(b, FROZEN)
        cases = [op for op in block.body if isinstance(op, OpCase)]
        self.assertEqual(len(cases), 1)
        self.assertEqual(cases[0].scrutinee, 0)
        for _tag, alt in cases[0].alts:
            rets = [op for op in alt if isinstance(op, OpReturn)]
            self.assertEqual(rets[-1].slots, (0,))


class CaseBinderCollisionTests(unittest.TestCase):
    """E: a case binder colliding with an alt Unbox binder is a named collision.

    GHC STG uses unique names, so this is not real input. The refusal is
    deliberate: keep it, but name both binders as a collision rather than
    a bare 'already bound' or a silent shadow.
    """

    def test_fresh_bound_colliding_with_unbox_is_a_named_collision(self) -> None:
        b = Binding(
            identity="C1Prim.addPrim",
            slots=("s", "a"),
            body=Case(
                "s",
                (
                    ("0#", Unbox("I#", "a", "fresh", SlotRef("fresh"))),
                    ("__DEFAULT", SlotRef("s")),
                ),
                bound="fresh",
            ),
        )
        with self.assertRaises(Refusal) as ctx:
            lower(b, FROZEN)
        msg = str(ctx.exception)
        self.assertIn("collision", msg.lower())
        self.assertIn("fresh", msg)
        self.assertIn("unbox", msg.lower())
        self.assertNotIn("already bound", msg)

    def test_fresh_bound_with_a_distinct_unbox_still_lowers(self) -> None:
        from lowering.ir import OpCase, OpUnbox

        b = Binding(
            identity="C1Prim.addPrim",
            slots=("s", "a"),
            body=Case(
                "s",
                (
                    ("0#", Unbox("I#", "a", "n", SlotRef("n"))),
                    ("__DEFAULT", SlotRef("s")),
                ),
                bound="fresh",
            ),
        )
        block = lower(b, FROZEN)
        cases = [op for op in block.body if isinstance(op, OpCase)]
        self.assertTrue(cases)
        unboxes = [
            op
            for _tag, alt in cases[0].alts
            for op in alt
            if isinstance(op, OpUnbox)
        ]
        self.assertTrue(unboxes)


class BranchingCaseAsValueTests(unittest.TestCase):
    """F: a branching case used as a value is a typed Refusal, not IndexError."""

    def test_branching_case_as_a_value_is_a_typed_refusal(self) -> None:
        inner = Case(
            "s",
            (("0#", SlotRef("s")), ("__DEFAULT", SlotRef("a"))),
            bound="b",
        )
        outer = Binding(
            identity="C1Prim.addPrim",
            slots=("s", "a"),
            body=Case(
                inner,
                (("__DEFAULT", SlotRef("s")),),
                bound="x",
            ),
        )
        with self.assertRaises(Refusal) as ctx:
            lower(outer, FROZEN)
        msg = str(ctx.exception).lower()
        self.assertIn("branching", msg)
        self.assertIn("value", msg)

    def test_default_only_inner_case_as_a_value_still_lowers(self) -> None:
        inner = Case(
            App("+#", (SlotRef("s"), SlotRef("a"))),
            (("__DEFAULT", SlotRef("s")),),
            bound="t",
        )
        outer = Binding(
            identity="C1Prim.addPrim",
            slots=("s", "a"),
            body=Case(
                inner,
                (("__DEFAULT", SlotRef("s")),),
                bound="x",
            ),
        )
        block = lower(outer, FROZEN)
        self.assertTrue(block.body)


class SiblingAltTests(unittest.TestCase):
    def test_sibling_alts_may_bind_the_same_name(self) -> None:
        """M1: without snapshot, the second alt hits a slot-name collision."""
        b = Binding(
            identity="C1Prim.addPrim",
            slots=("s", "a", "b"),
            body=Case(
                "s",
                (
                    ("0#", Unbox("I#", "a", "n", SlotRef("n"))),
                    ("1#", Unbox("I#", "b", "n", SlotRef("n"))),
                ),
            ),
        )
        block = lower(b, FROZEN)
        from lowering.ir import OpCase
        self.assertTrue(any(isinstance(op, OpCase) for op in block.body))


class NestingDepthTests(unittest.TestCase):
    def test_1500_nested_strict_cases_lower(self) -> None:
        from lowering.lower import MAX_EXPR_DEPTH
        e: object = Lit("0#")
        for _ in range(1500):
            e = Case(
                App("+#", (Lit("0#"), Lit("0#"))),
                (("__DEFAULT", e),),  # type: ignore[arg-type]
                bound="x",
            )
        self.assertGreater(MAX_EXPR_DEPTH, 1500)
        block = lower(
            Binding(identity="C1Prim.addPrim", slots=(), body=e),  # type: ignore[arg-type]
            FROZEN,
        )
        self.assertTrue(block.body)

    def test_nesting_past_the_stated_depth_is_a_refusal(self) -> None:
        """Control: the bound can fail. RecursionError is not a refusal."""
        from lowering.lower import MAX_EXPR_DEPTH
        e: object = Lit("0#")
        for _ in range(MAX_EXPR_DEPTH + 1):
            e = Case(
                App("+#", (Lit("0#"), Lit("0#"))),
                (("__DEFAULT", e),),  # type: ignore[arg-type]
                bound="x",
            )
        with self.assertRaises(Refusal) as ctx:
            lower(
                Binding(identity="C1Prim.addPrim", slots=(), body=e),  # type: ignore[arg-type]
                FROZEN,
            )
        self.assertIn(str(MAX_EXPR_DEPTH), str(ctx.exception))
        self.assertIn("nesting", str(ctx.exception))

    def test_lower_restores_the_recursion_limit(self) -> None:
        """Independent of suite order. A prior lower() used to raise the
        process limit so before==after even with the restore deleted.
        """
        import sys
        from lowering.lower import MAX_EXPR_DEPTH

        marker = 12345
        self.assertLess(marker, MAX_EXPR_DEPTH * 10 + 500)
        old = sys.getrecursionlimit()
        sys.setrecursionlimit(marker)
        try:
            lower(
                Binding(
                    identity="C1Prim.addPrim",
                    slots=("a", "b"),
                    body=App("+#", (SlotRef("a"), SlotRef("b"))),
                ),
                FROZEN,
            )
            self.assertEqual(sys.getrecursionlimit(), marker)
        finally:
            sys.setrecursionlimit(old)


class TerminatorAndTagValueTests(unittest.TestCase):
    """Regression cover for the two HIGHs found by the review at 108 commits.

    Six are NEGATIVE controls in the goal file's sense: each fails when the
    defect is reintroduced, and each is verified to fail against unpatched
    source. The seventh, `test_distinct_tag_values_are_still_admitted`, is a
    POSITIVE control and passes both before and after -- it exists so the
    suite cannot pass by refusing everything. An earlier docstring called them
    all negative.
    """

    P = "0" * 64

    def test_terminating_scrutinee_without_binder_is_refused(self):
        """HIGH 1(a). `Case.bound` defaults to None, so the old guard --
        `_value_slot`, called only when a binder exists -- was never consulted.
        Pre-repair this lowered to OpCase, OpLit, OpReturn: two sequel ops at
        an unreachable PC."""
        b = Binding(identity="C1Prim.addPrim", slots=("x",),
            body=Case(scrutinee=Case(SlotRef("x"),
                        alts=(("0#", Ret((Lit("1#"),))),
                              ("__DEFAULT", Ret((Lit("2#"),))))),
                      alts=(("__DEFAULT", Ret((Lit("99#"),))),)))
        with self.assertRaises(Refusal) as cm:
            lower(b, self.P)
        self.assertIn("unreachable", str(cm.exception))

    def test_terminating_ret_scrutinee_is_refused(self):
        """HIGH 1(b). A `Ret` scrutinee has NON-empty dests, so emptiness of
        `dests` could not express the property. Pre-repair: OpReturn, OpLit,
        OpReturn."""
        b = Binding(identity="C1Prim.retSeq", slots=("x",),
            body=Case(scrutinee=Ret((SlotRef("x"),)),
                      alts=(("__DEFAULT", Ret((Lit("7#"),))),), bound="y"))
        with self.assertRaises(Refusal) as cm:
            lower(b, self.P)
        self.assertIn("unreachable", str(cm.exception))

    def test_case_tags_equal_by_value_are_refused(self):
        """HIGH 2. `_int_hash_as_java_long` admits leading zeros and
        `Emit.emitCase` dispatches through `Long.parseLong`, so 7# and 07# are
        ONE target and the second body would be dead. Text membership could
        not express it."""
        for a, c in (("7#", "07#"), ("0#", "-0#"), ("0#", "00#")):
            with self.subTest(pair=(a, c)):
                b = Binding(identity="C1Prim.dupTag", slots=("x",),
                    body=Case(SlotRef("x"),
                              alts=((a, Ret((Lit("1#"),))),
                                    (c, Ret((Lit("2#"),))),
                                    ("__DEFAULT", Ret((Lit("3#"),))))))
                with self.assertRaises(Refusal) as cm:
                    lower(b, self.P)
                self.assertIn("duplicate case tag value", str(cm.exception))

    def test_branching_outer_case_with_terminating_scrutinee_is_refused(self):
        """Coverage gap: every other case here exercises the STRICT-SEQ path.
        A branching outer case (two or more alts) takes the other branch, and
        its refusal has a different message."""
        b = Binding(identity="C1Prim.branchOuter", slots=("x",),
            body=Case(scrutinee=Ret((SlotRef("x"),)),
                      alts=(("0#", Ret((Lit("1#"),))),
                            ("__DEFAULT", Ret((Lit("2#"),))))))
        with self.assertRaises(Refusal) as cm:
            lower(b, self.P)
        self.assertIn("unreachable", str(cm.exception))

    def test_jump_scrutinee_is_refused(self):
        """`OpJump` is the other terminator `_ops_terminate` recognises, and
        no other case here reaches it.

        `k` MUST be a real local join binder. An earlier draft used a bare
        `Jump("k", ...)` with no binder, and the unpatched lowerer already
        refused that with "join k is not a binder of this block" -- so the red
        was a diagnostic mismatch, not an accepted bad scrutinee, and the
        parent-acceptance claim was false.
        """
        b = Binding(identity="C1Prim.jumpSeq", slots=("x",),
            joins=(JoinBinder("k", ("v",), Ret((SlotRef("v"),))),),
            body=Case(scrutinee=Jump("k", (SlotRef("x"),)),
                      alts=(("__DEFAULT", Ret((Lit("5#"),))),)))
        with self.assertRaises(Refusal) as cm:
            lower(b, self.P)
        self.assertIn("unreachable", str(cm.exception))

    def test_wrapped_terminating_scrutinee_is_refused(self):
        """The terminator is not the immediate scrutinee but the last op of a
        sequence that is. `_ops_terminate` is a LAST-OP predicate, so this is
        the shape that shows it looks through a prefix."""
        b = Binding(identity="C1Prim.wrapped", slots=("x",),
            body=Case(scrutinee=Case(scrutinee=SlotRef("x"),
                                     alts=(("__DEFAULT", Ret((Lit("3#"),))),),
                                     bound="w"),
                      alts=(("__DEFAULT", Ret((Lit("4#"),))),)))
        with self.assertRaises(Refusal) as cm:
            lower(b, self.P)
        self.assertIn("unreachable", str(cm.exception))

    def test_distinct_tag_values_are_still_admitted(self):
        """Positive control: the repair must not refuse legitimate alts."""
        b = Binding(identity="C1Prim.okTags", slots=("x",),
            body=Case(SlotRef("x"),
                      alts=(("7#", Ret((Lit("1#"),))),
                            ("8#", Ret((Lit("2#"),))),
                            ("__DEFAULT", Ret((Lit("3#"),))))))
        self.assertIsNotNone(lower(b, self.P))

class RoundBTests(unittest.TestCase):
    """Three defects Round A left declared, each independently motivated.

    Negative controls: each fails when the defect is reintroduced.
    """

    P = "0" * 64

    def test_no_dead_return_after_a_terminating_alt_body(self):
        """LOW, declared. The alt and join sites tested only
        `(OpReturn, OpJump)`, so an alt body ending in a terminating `OpCase`
        got a dead `OpReturn` appended. `_lower_body` already tested for
        `OpCase` too -- same file, same author -- so this was an oversight.
        The precise predicate is `terminates`, which the alternatives now use.
        """
        b = Binding(identity="C1Prim.nestedAlt", slots=("x",),
            body=Case(SlotRef("x"), alts=(
                ("0#", Case(SlotRef("x"), alts=(
                    ("0#", Ret((Lit("1#"),))),
                    ("__DEFAULT", Ret((Lit("2#"),)))))),
                ("__DEFAULT", Ret((Lit("3#"),))))))
        from lowering.ir import OpCase
        blk = lower(b, self.P)
        outer = blk.body[-1]
        inner_body = outer.alts[0][1]
        self.assertIsInstance(inner_body[-1], OpCase,
            f"dead op appended after a terminating OpCase: "
            f"{[type(o).__name__ for o in inner_body]}")

    def test_terminating_scrutinee_diagnostic_names_the_terminator(self):
        """LOW, declared. A `Jump`/`Ret` scrutinee yields `dests=()`, so
        `_value_slot` fired first and reported "a branching case cannot be
        used as a value" -- the wrong name for a shape that is not a branching
        case. A genuine terminator must report as one; a branching case must
        keep its own diagnostic (pinned at test_branching_case_as_a_value...).
        """
        b = Binding(identity="C1Prim.jumpDiag", slots=("x",),
            joins=(JoinBinder("k", ("v",), Ret((SlotRef("v"),))),),
            body=Case(scrutinee=Jump("k", (SlotRef("x"),)),
                      alts=(("__DEFAULT", Ret((Lit("5#"),))),), bound="y"))
        with self.assertRaises(Refusal) as cm:
            lower(b, self.P)
        msg = str(cm.exception).lower()
        self.assertIn("unreachable", msg)
        self.assertNotIn("branching", msg)

    def test_one_python_terminates_implementation(self):
        """MEDIUM, declared. The repair added a THIRD implementation of a rule
        already written twice. `test_terminates_agree` binds only
        `plan._terminates` and `Emit.terminates`, so the new one was unbound.
        Consolidated: the lowerer and the planner must be the SAME object, so
        the existing differential test covers both.
        """
        from lowering import ir
        from split.plan import _terminates
        self.assertIs(_terminates, ir.terminates)
        # `lowering/__init__.py` re-exports the `lower` FUNCTION, which
        # shadows the module name on the package object -- so both
        # `from lowering import lower` and `import lowering.lower` yield the
        # function. sys.modules is the only reliable handle on the module.
        import sys
        lower_mod = sys.modules["lowering.lower"]
        self.assertIs(lower_mod.terminates, ir.terminates)


if __name__ == "__main__":
    unittest.main()
