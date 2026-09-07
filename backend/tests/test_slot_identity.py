# SPDX-License-Identifier: Apache-2.0
"""Distinct parameters must occupy DISTINCT slots, not merely the right count.

Governor review of Goal 0004 step 3. The step-3 suite asserts that
`swapTup` lowers to two params despite `Arity=1`, and that its apply carries
two arguments. Measured: collapsing every slot index to 0 --

    self._env = {name: i for i, name in enumerate(params)}
    self._env = {name: 0 for name in params}          # the mutation

-- leaves all 48 tests GREEN. The count is checked; the identity is not. A
lowering that aliased every parameter onto slot 0 would ship.

That is the shape periodic review 983 found nine times: a guard that measures
the size of a thing and is named for a property of it.
"""
from __future__ import annotations

import pathlib
import sys
import unittest

ROOT = pathlib.Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "backend"))

from lowering.ir import App, Binding, OpApply, SlotRef  # noqa: E402
from lowering.lower import lower  # noqa: E402

FROZEN = "0" * 64


def _swap_tup() -> Binding:
    """`(# Int#, Int# #) -> (# Int#, Int# #)`: Arity=1, two unarised slots."""
    return Binding(
        identity="C5Unar.swapTup",
        source_arity=1,
        slots=("us0", "us1"),
        body=App("(#,#)", (SlotRef("us1"), SlotRef("us0"))),
    )


class SlotIdentityTests(unittest.TestCase):
    def test_the_fixture_really_has_two_distinct_slots(self) -> None:
        """Control. If the fixture collapsed, everything below is vacuous."""
        b = _swap_tup()
        self.assertEqual(len(b.slots), 2)
        self.assertEqual(len(set(b.slots)), 2)

    def test_distinct_params_get_DISTINCT_slot_indices(self) -> None:
        block = lower(_swap_tup(), FROZEN)
        self.assertEqual(
            len(set(block.params)), len(block.params),
            f"parameters alias onto the same slot: {block.params!r}. Distinct "
            "unarised components must occupy distinct slots, or every "
            "unboxed-tuple argument is read from one bank index.")

    def test_an_apply_reads_DISTINCT_argument_slots(self) -> None:
        block = lower(_swap_tup(), FROZEN)
        applies = [op for op in block.body if isinstance(op, OpApply)]
        self.assertTrue(applies, "the fixture lowered to no apply")
        args = applies[0].args
        self.assertEqual(
            len(set(args)), len(args),
            f"the apply reads the same slot twice: {args!r}. swapTup swaps two "
            "components; reading one index twice is not a swap.")


if __name__ == "__main__":
    unittest.main()
