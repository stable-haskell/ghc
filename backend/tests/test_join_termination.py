#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""A join body that falls through drops the rest of the method, silently.

The same defect as H3 (a shard ending on a fall-through CASE) and Fable's
HIGH-A (``Emit.terminates`` treating every CASE as terminating), one level
down: those asked about method bodies, and nothing asked about join bodies.

Measured before the fix, hand-built Block with a join whose body ends in a
fall-through CASE and a second join after it::

    fall-through join   rc=0  results=  values=          <- empty
    control, returning  rc=0  results=1 values=3

``check_plan`` accepted it and the emitter ran it to an empty answer.

``lower()`` cannot produce a fall-through join body -- measured over a
returning join and a join whose body is a CASE, both terminate -- so this is
reachable by hand-built IR only. That is the same reachability H3 and HIGH-A
were graded HIGH on, and the grade is kept consistent with them deliberately.

Does NOT cover: a join body that falls through in a *lowered* block (none
exists), join bodies across a shard boundary (joins are block-local and
`check_plan` refuses a join crossing a shard), or the emitter's own view of
join termination.
"""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
BACKEND = HERE.parent
sys.path.insert(0, str(BACKEND))

from emit.emit import Refusal as EmitRefusal, emit_block  # noqa: E402
from lowering.ir import (  # noqa: E402
    Block,
    Join,
    OpApply,
    OpCase,
    OpJump,
    OpReturn,
)
from split.plan import Refusal, check_plan, plan_block  # noqa: E402

FROZEN = "ab" * 32
NAME = "ghcjvm.p" + FROZEN + ".C1Prim.addPrim$s0"


def _add() -> OpApply:
    return OpApply("+#", (0, 1), (1,))


def _block(join_body) -> Block:
    return Block(
        identity="C1Prim.addPrim",
        name=NAME,
        params=(0, 1),
        body=(OpJump("k", (0,)),),
        joins=(
            Join("k", (0,), join_body),
            Join("k2", (0,), (OpApply("+#", (1, 1), (1,)), OpReturn((1,)))),
        ),
    )


class JoinTerminationTests(unittest.TestCase):
    def test_a_join_body_that_falls_through_is_refused(self) -> None:
        """Before the fix this planned and ran to an empty result."""
        fallthrough = (_add(), OpCase(0, (("__DEFAULT", (_add(),)),)))
        with self.assertRaises(Refusal) as ctx:
            check_plan(plan_block(_block(fallthrough)))
        msg = str(ctx.exception)
        self.assertIn("k", msg)
        self.assertIn("join", msg.lower())

    def test_a_returning_join_body_still_plans(self) -> None:
        """The control: the rule must not refuse every join."""
        returning = (_add(), OpReturn((1,)))
        check_plan(plan_block(_block(returning)))

    def test_a_join_body_ending_in_a_terminating_case_still_plans(self) -> None:
        """A CASE whose every alt terminates is fine -- the alts decide."""
        term = (_add(), OpCase(0, (("__DEFAULT", (OpReturn((1,)),)),)))
        check_plan(plan_block(_block(term)))

    def test_a_join_body_ending_in_a_jump_still_plans(self) -> None:
        jumping = (_add(), OpJump("k2", (0,)))
        check_plan(plan_block(_block(jumping)))

    def test_a_join_body_that_falls_through_is_refused_by_emit_block(self) -> None:
        """HIGH-M2: emit_block must not bypass check_plan."""
        fallthrough = (_add(), OpCase(0, (("__DEFAULT", (_add(),)),)))
        with self.assertRaises(EmitRefusal) as ctx:
            emit_block(
                _block(fallthrough),
                Path(tempfile.mkdtemp(prefix="jvm-join-")) / "ft",
            )
        msg = str(ctx.exception)
        self.assertIn("k", msg)
        self.assertIn("join", msg.lower())

    def test_a_returning_join_still_emits_through_emit_block(self) -> None:
        """A legitimate unsplit block still emits."""
        returning = (_add(), OpReturn((1,)))
        data, _binary, member = emit_block(
            _block(returning),
            Path(tempfile.mkdtemp(prefix="jvm-join-ok-")) / "ok",
        )
        self.assertGreater(len(data), 0)
        self.assertTrue(member)
