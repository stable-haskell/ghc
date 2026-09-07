#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Split/shard planning over IR. Freeze §4: each check has a control.

Budgets are Goal 0001's. Planning does not emit. Joins do not cross shards.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
BACKEND = HERE.parent
sys.path.insert(0, str(BACKEND))

from emit.emit import (  # noqa: E402
    compile_skeleton,
    emit_block,
    emit_class,
    inspect_sizes,
)
from lowering.ir import (  # noqa: E402
    App,
    Binding,
    Block,
    Join,
    JoinBinder,
    Jump,
    OpApply,
    OpJump,
    OpReturn,
    Ret,
    SlotRef,
)
from lowering.lower import lower  # noqa: E402
from naming.names import name_entity  # noqa: E402
from split.plan import (  # noqa: E402
    METHOD_CODE_MAX,
    POOL_MAX,
    SPLIT_BLOCK_MAX,
    Plan,
    Refusal,
    Shard,
    check_plan,
    estimate_block,
    jump_targets,
    plan_block,
)

FROZEN = "ab" * 32
JAVA = os.environ.get("JAVA", "java")

# Lower bound on actual +# bytecode so an unsplit method is over 8000,
# not merely over the conservative estimate.
N_OVER = SPLIT_BLOCK_MAX // 12 + 80


def _named_block(
    ops: tuple,
    joins: tuple = (),
    identity: str = "C1Prim.addPrim",
    shard: int = 0,
) -> Block:
    named = name_entity(identity, FROZEN, shard)
    return Block(
        identity=identity,
        name=named.qualified,
        params=(0, 1),
        body=ops,
        joins=joins,
    )


def _chain(n: int, with_join: bool = False) -> Block:
    ops: list = [OpApply("+#", (0, 1), (1,)) for _ in range(n)]
    joins: tuple = ()
    if with_join:
        ops.append(OpJump("k", (1,)))
        joins = (Join("k", (2,), (OpReturn((2,)),)),)
    else:
        ops.append(OpReturn((1,)))
    return _named_block(tuple(ops), joins)


def _field(stdout: str, name: str) -> str:
    prefix = name + "="
    for line in stdout.splitlines():
        if line.startswith(prefix):
            return line[len(prefix):]
    raise AssertionError(f"no {name}= line in {stdout!r}")


class BudgetPinTests(unittest.TestCase):
    def test_budgets_are_goal_0001s(self) -> None:
        self.assertEqual(METHOD_CODE_MAX, 65535)
        self.assertEqual(POOL_MAX, 65535)
        self.assertEqual(SPLIT_BLOCK_MAX, 8000)

    def test_plan_module_does_not_emit(self) -> None:
        src = (BACKEND / "split" / "plan.py").read_text(encoding="utf-8")
        self.assertNotIn("from emit", src)
        self.assertNotIn("import emit", src)
        self.assertNotIn("classfile", src.lower())
        self.assertNotIn("Emit", src)


class SmallBlockTests(unittest.TestCase):
    def test_a_small_block_is_one_shard(self) -> None:
        block = lower(
            Binding(
                identity="C1Prim.addPrim",
                slots=("a", "b"),
                body=App("+#", (SlotRef("a"), SlotRef("b"))),
            ),
            FROZEN,
        )
        self.assertLessEqual(estimate_block(block), SPLIT_BLOCK_MAX)
        plan = plan_block(block)
        self.assertEqual(len(plan.shards), 1)
        self.assertIsNone(plan.shards[0].continue_to)
        self.assertEqual(plan.shards[0].block.name, block.name)


class OversizedTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-split-"))
        cls.cp = compile_skeleton(cls.work / "cp")
        cls.block = _chain(N_OVER)
        cls.plan = plan_block(cls.block)

    def test_the_fixture_is_over_the_split_threshold(self) -> None:
        self.assertGreater(estimate_block(self.block), SPLIT_BLOCK_MAX)
        self.assertGreater(N_OVER, 1)

    def test_unsplit_oversized_code_exceeds_8000(self) -> None:
        """Control: without the plan, one method is over the split budget."""
        data, _binary, member = emit_block(
            self.block, self.work / "unsplit", self.cp
        )
        sizes = inspect_sizes(data, self.work / "unsplit-sz", self.cp)
        self.assertGreater(sizes[member], SPLIT_BLOCK_MAX, sizes)
        self.assertLessEqual(sizes[member], METHOD_CODE_MAX)

    def test_plan_splits_and_each_shard_fits(self) -> None:
        self.assertGreater(len(self.plan.shards), 1)
        for s in self.plan.shards:
            est = estimate_block(s.block)
            if s.continue_to:
                est += 16
            self.assertLessEqual(est, SPLIT_BLOCK_MAX, s.index)

    def test_one_shard_plan_of_oversized_is_refused(self) -> None:
        """Control: a planner that does not split fails check_plan."""
        planted = Plan((Shard(0, self.block, None),))
        with self.assertRaises(Refusal) as ctx:
            check_plan(planted)
        self.assertIn("SPLIT_BLOCK_MAX", str(ctx.exception))

    def test_shards_emit_verify_and_run(self) -> None:
        data, binary, members = emit_class(
            self.plan.blocks,
            self.work / "split",
            self.cp,
            continues=tuple(s.continue_to for s in self.plan.shards),
        )
        sizes = inspect_sizes(data, self.work / "split-sz", self.cp)
        self.assertLessEqual(sizes["pool"], POOL_MAX, sizes)
        for s in self.plan.shards:
            mem = members[s.index]
            self.assertIn(mem, sizes, sizes)
            self.assertLessEqual(sizes[mem], SPLIT_BLOCK_MAX, sizes)
            self.assertLessEqual(sizes[mem], METHOD_CODE_MAX, sizes)
            self.assertLessEqual(
                estimate_block(s.block) + (16 if s.continue_to else 0),
                10**9,
            )
            self.assertGreaterEqual(
                estimate_block(s.block) + (16 if s.continue_to else 0),
                sizes[mem],
                f"estimate under-shot shard {s.index}: "
                f"est={estimate_block(s.block)} actual={sizes[mem]}",
            )

        dest = self.work / "run.class"
        dest.write_bytes(data)
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", binary,
                "--method", members[0],
                "--set-long", "0=1",
                "--set-long", "1=0",
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "values"), str(N_OVER))


class JoinLocalTests(unittest.TestCase):
    def test_a_join_does_not_cross_a_shard(self) -> None:
        block = _chain(N_OVER, with_join=True)
        plan = plan_block(block)
        self.assertGreater(len(plan.shards), 1)
        for s in plan.shards:
            have = {j.label for j in s.block.joins}
            for lab in jump_targets(s.block.body):
                self.assertIn(lab, have, f"shard {s.index} JUMP {lab} has no join")
            for j in s.block.joins:
                for lab in jump_targets(j.body):
                    self.assertIn(lab, have)

    def test_planted_join_crossing_is_observed_failing(self) -> None:
        """Control: JUMP in shard 0, join body in shard 1."""
        jump_only = _named_block((OpJump("k", (1,)),), (), shard=0)
        join_only = _named_block(
            (OpReturn((2,)),),
            (Join("k", (2,), (OpReturn((2,)),)),),
            shard=1,
        )
        planted = Plan((
            Shard(0, jump_only, "addPrim$s1"),
            Shard(1, join_only, None),
        ))
        with self.assertRaises(Refusal) as ctx:
            check_plan(planted)
        self.assertIn("crosses", str(ctx.exception))
        block = _chain(N_OVER, with_join=True)
        check_plan(plan_block(block))

    def test_lowered_parity_joins_stay_in_one_shard(self) -> None:
        odd = JoinBinder("odd", ("k",), Ret((SlotRef("k"),)))
        even = JoinBinder("even", ("k",), Jump("odd", (SlotRef("k"),)))
        block = lower(
            Binding(
                "C4Rec.parity",
                ("n",),
                Jump("odd", (SlotRef("n"),)),
                (odd, even),
            ),
            FROZEN,
        )
        plan = plan_block(block)
        self.assertEqual(len(plan.shards), 1)
        have = {j.label for j in plan.shards[0].block.joins}
        self.assertEqual(have, {"odd", "even"})


class EstimateBoundTests(unittest.TestCase):
    def test_estimate_is_an_upper_bound_on_emitted_code(self) -> None:
        work = Path(tempfile.mkdtemp(prefix="jvm-est-"))
        cp = compile_skeleton(work / "cp")
        block = lower(
            Binding(
                identity="C1Prim.addPrim",
                slots=("a", "b"),
                body=App("+#", (SlotRef("a"), SlotRef("b"))),
            ),
            FROZEN,
        )
        data, _b, member = emit_block(block, work / "one", cp)
        sizes = inspect_sizes(data, work / "sz", cp)
        self.assertGreaterEqual(estimate_block(block), sizes[member], sizes)

    def test_wide_jump_estimate_covers_sipush_copySlot(self) -> None:
        """F6: 300-arg jump over slots 128..727. COST_COPY_SLOT=24 under-shot."""
        n = 300
        args = tuple(range(128, 128 + n))
        params = tuple(range(428, 428 + n))
        named = name_entity("C1Prim.addPrim", FROZEN)
        block = Block(
            identity="C1Prim.addPrim",
            name=named.qualified,
            params=tuple(range(728)),
            body=(OpJump("k", args),),
            joins=(Join("k", params, (OpReturn((params[0],)),)),),
        )
        work = Path(tempfile.mkdtemp(prefix="jvm-f6-"))
        cp = compile_skeleton(work / "cp")
        est = estimate_block(block)
        data, _b, member = emit_block(block, work / "jmp", cp)
        sizes = inspect_sizes(data, work / "sz", cp)
        actual = sizes[member]
        self.assertGreaterEqual(
            est,
            actual,
            f"estimate {est} < emitted {actual} (SPLIT_BLOCK_MAX={SPLIT_BLOCK_MAX})",
        )


if __name__ == "__main__":
    unittest.main()
