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
    Refusal as EmitRefusal,
    compile_skeleton,
    emit_block,
    emit_class,
    inspect_sizes,
)
from lowering.ir import (  # noqa: E402
    ADMITTED_FORMS,
    FORM_ARITY,
    FORM_WIDTH,
    App,
    Binding,
    Block,
    Join,
    JoinBinder,
    Jump,
    Op,
    OpApply,
    OpCase,
    OpJump,
    OpLit,
    OpReturn,
    OpUnbox,
    Ret,
    SlotRef,
)
from lowering.lower import lower  # noqa: E402
from naming.names import name_entity  # noqa: E402
from split.plan import (  # noqa: E402
    COST_APPLY,
    COST_CONTINUE,
    METHOD_CODE_MAX,
    POOL_MAX,
    SPLIT_BLOCK_MAX,
    Plan,
    Refusal,
    Shard,
    check_plan,
    estimate_block,
    estimate_class_pool,
    estimate_pool,
    jump_targets,
    plan_block,
    _terminates,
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

    def test_jump_nested_in_a_case_alt_stays_in_the_same_shard(self) -> None:
        """MEDIUM-N: jump_targets must descend into CASE alts.

        Removing the OpCase branch from jump_targets used to leave the
        suite green. A JUMP inside a CASE in shard 0 must keep join k
        on shard 0; the jump path and the fall-through path both run.
        """
        n = N_OVER
        ops: list = [
            OpCase(
                0,
                (
                    ("0#", (OpJump("k", (1,)),)),
                    ("__DEFAULT", ()),
                ),
            ),
        ]
        ops.extend(OpApply("+#", (0, 1), (1,)) for _ in range(n))
        ops.append(OpReturn((1,)))
        block = _named_block(
            tuple(ops),
            joins=(Join("k", (2,), (OpReturn((2,)),)),),
        )
        plan = plan_block(block)
        self.assertGreater(len(plan.shards), 1)
        s0 = plan.shards[0]
        self.assertIn("k", {j.label for j in s0.block.joins})
        self.assertIn("k", jump_targets(s0.block.body))
        work = Path(tempfile.mkdtemp(prefix="jvm-ncasej-"))
        cp = compile_skeleton(work / "cp")
        data, binary, members = emit_class(
            plan.blocks,
            work / "nj",
            cp,
            continues=tuple(s.continue_to for s in plan.shards),
        )
        dest = work / "nj.class"
        dest.write_bytes(data)

        def run(slot0: str, slot1: str) -> str:
            r = subprocess.run(
                [
                    JAVA, "-Xverify:all", "-cp", str(cp),
                    "ghcjvm.runtime.Launch",
                    "--bytes", str(dest),
                    "--name", binary,
                    "--method", members[0],
                    "--set-long", "0=" + slot0,
                    "--set-long", "1=" + slot1,
                ],
                capture_output=True, text=True,
            )
            self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
            return _field(r.stdout, "values")

        self.assertEqual(run("0", "1"), "1")
        self.assertEqual(run("1", "0"), str(n))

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


class FallthroughCaseSplitTests(unittest.TestCase):
    """H3: OpCase is not terminating unless every alt terminates."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-h3-"))
        cls.cp = compile_skeleton(cls.work / "cp")
        # 164 × +# + fall-through CASE is the last op that still fits
        # SPLIT_BLOCK_MAX with a continue; the next +# starts shard 1.
        # 164 + 40 = 204.
        n0, n1 = 164, 40
        ops: list = [OpApply("+#", (0, 1), (1,)) for _ in range(n0)]
        ops.append(OpCase(1, (("__DEFAULT", ()),)))
        ops.extend(OpApply("+#", (0, 1), (1,)) for _ in range(n1))
        ops.append(OpReturn((1,)))
        cls.block = _named_block(tuple(ops))
        cls.n_total = n0 + n1

    def _run(self, data: bytes, binary: str, member: str, dest: Path):
        dest.write_bytes(data)
        return subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", binary,
                "--method", member,
                "--set-long", "0=1",
                "--set-long", "1=0",
            ],
            capture_output=True, text=True,
        )

    def test_fallthrough_case_split_runs_the_whole_chain(self) -> None:
        """Unsplit and split both print values=204. continue_to must be set."""
        unsplit, binary, member = emit_block(
            self.block, self.work / "unsplit", self.cp
        )
        r = self._run(unsplit, binary, member, self.work / "unsplit.class")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "values"), "204")

        plan = plan_block(self.block)
        self.assertGreater(len(plan.shards), 1)
        self.assertIsNotNone(plan.shards[0].continue_to)

        data, binary, members = emit_class(
            plan.blocks,
            self.work / "split",
            self.cp,
            continues=tuple(s.continue_to for s in plan.shards),
        )
        r = self._run(data, binary, members[0], self.work / "split.class")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "values"), "204")

    def test_check_plan_refuses_a_broken_continue_chain(self) -> None:
        """Non-final shard with continue_to=None is a typed refusal."""
        a = _named_block((OpApply("+#", (0, 1), (1,)),), shard=0)
        b = _named_block((OpReturn((1,)),), shard=1)
        planted = Plan((Shard(0, a, None), Shard(1, b, None)))
        with self.assertRaises(Refusal) as ctx:
            check_plan(planted)
        self.assertIn("continue", str(ctx.exception).lower())

    def test_two_fallthrough_cases_split_runs_the_whole_chain(self) -> None:
        """A: peel must be while. ncase=2 used to leave shard 0 ending on CASE."""
        n0, ncase, n1 = 163, 2, 40
        ops: list = [OpApply("+#", (0, 1), (1,)) for _ in range(n0)]
        for _ in range(ncase):
            ops.append(OpCase(1, (("__DEFAULT", ()),)))
        ops.extend(OpApply("+#", (0, 1), (1,)) for _ in range(n1))
        ops.append(OpReturn((1,)))
        block = _named_block(tuple(ops))
        want = str(n0 + n1)
        unsplit, binary, member = emit_block(block, self.work / "ncase2-u", self.cp)
        r = self._run(unsplit, binary, member, self.work / "ncase2-u.class")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "values"), want)

        plan = plan_block(block)
        self.assertGreater(len(plan.shards), 1)
        for s in plan.shards[:-1]:
            last = s.block.body[-1] if s.block.body else None
            self.assertFalse(
                isinstance(last, OpCase) and not _terminates(s.block.body),
                f"shard {s.index} ends on fall-through CASE",
            )
        data, binary, members = emit_class(
            plan.blocks,
            self.work / "ncase2-s",
            self.cp,
            continues=tuple(s.continue_to for s in plan.shards),
        )
        r = self._run(data, binary, members[0], self.work / "ncase2-s.class")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "values"), want)

    def test_nested_fallthrough_case_runs_the_ops_after(self) -> None:
        """HIGH-A: Emit.terminates must recurse into CASE alts, like plan._terminates.

        [CASE(0#:[add, CASE(0#:[add], DEFAULT:[add])], DEFAULT:[add]), add, RETURN]
        used to print values= empty because the inner CASE was treated as
        terminating and emitted clearResults; return.
        """
        add = OpApply("+#", (0, 1), (1,))
        inner = OpCase(1, (
            ("0#", (add,)),
            ("__DEFAULT", (add,)),
        ))
        outer = OpCase(1, (
            ("0#", (add, inner)),
            ("__DEFAULT", (add,)),
        ))
        block = _named_block((outer, add, OpReturn((1,))))
        data, binary, member = emit_block(block, self.work / "nested-ft", self.cp)
        r = self._run(data, binary, member, self.work / "nested-ft.class")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertEqual(_field(r.stdout, "values"), "3")

    def test_check_plan_refuses_nonfinal_fallthrough_case(self) -> None:
        """A: continue_to set is not enough if the shard ends on fall-through CASE."""
        s0 = _named_block(
            (OpApply("+#", (0, 1), (1,)), OpCase(1, (("__DEFAULT", ()),))),
            shard=0,
        )
        s1 = _named_block((OpReturn((1,)),), shard=1)
        planted = Plan((
            Shard(0, s0, "addPrim$s1"),
            Shard(1, s1, None),
        ))
        with self.assertRaises(Refusal) as ctx:
            check_plan(planted)
        msg = str(ctx.exception).lower()
        self.assertTrue("case" in msg or "fall" in msg, ctx.exception)

    def test_emit_class_refuses_nonfinal_fallthrough_case(self) -> None:
        """MEDIUM-B: emit_class must not accept a shape check_plan would refuse."""
        s0 = _named_block(
            (OpApply("+#", (0, 1), (1,)), OpCase(1, (("__DEFAULT", ()),))),
            shard=0,
        )
        s1 = _named_block((OpReturn((1,)),), shard=1)
        with self.assertRaises(EmitRefusal) as ctx:
            emit_class(
                (s0, s1),
                self.work / "bypass",
                self.cp,
                continues=("addPrim$s1", None),
            )
        msg = str(ctx.exception).lower()
        self.assertTrue("case" in msg or "fall" in msg, ctx.exception)

    def test_mid_body_return_still_plans(self) -> None:
        """B: a terminating non-final shard needs no continue (dead code after)."""
        ops: list = [OpApply("+#", (0, 1), (1,)) for _ in range(165)]
        ops.append(OpReturn((1,)))
        ops.extend(OpApply("+#", (0, 1), (1,)) for _ in range(10))
        ops.append(OpReturn((1,)))
        block = _named_block(tuple(ops))
        plan = plan_block(block)
        self.assertGreater(len(plan.shards), 1)
        self.assertIsNone(plan.shards[0].continue_to)


def _member(shard: int) -> str:
    return name_entity("C1Prim.addPrim", FROZEN, shard).member_name


class ContinueChainTests(unittest.TestCase):
    """LOW-E: check_plan must verify continue *targets*, not only presence."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-chain-"))
        cls.cp = compile_skeleton(cls.work / "cp")

    def test_self_continue_is_refused(self) -> None:
        s0 = _named_block((OpApply("+#", (0, 1), (1,)),), shard=0)
        s1 = _named_block((OpReturn((1,)),), shard=1)
        planted = Plan((Shard(0, s0, _member(0)), Shard(1, s1, None)))
        with self.assertRaises(Refusal) as ctx:
            check_plan(planted)
        msg = str(ctx.exception)
        self.assertIn("0", msg)
        self.assertRegex(msg.lower(), r"itself|self")

    def test_continue_cycle_is_refused(self) -> None:
        s0 = _named_block((OpApply("+#", (0, 1), (1,)),), shard=0)
        s1 = _named_block((OpApply("+#", (0, 1), (1,)),), shard=1)
        planted = Plan((
            Shard(0, s0, _member(1)),
            Shard(1, s1, _member(0)),
        ))
        with self.assertRaises(Refusal) as ctx:
            check_plan(planted)
        msg = str(ctx.exception)
        self.assertIn("0", msg)
        self.assertIn("1", msg)
        self.assertIn("cycle", msg.lower())

    def test_continue_to_a_missing_shard_is_refused(self) -> None:
        s0 = _named_block((OpApply("+#", (0, 1), (1,)),), shard=0)
        s1 = _named_block((OpReturn((1,)),), shard=1)
        planted = Plan((Shard(0, s0, _member(9)), Shard(1, s1, None)))
        with self.assertRaises(Refusal) as ctx:
            check_plan(planted)
        msg = str(ctx.exception)
        self.assertIn("0", msg)
        self.assertIn("9", msg)

    def test_a_three_shard_chain_is_accepted(self) -> None:
        s0 = _named_block((OpApply("+#", (0, 1), (1,)),), shard=0)
        s1 = _named_block((OpApply("+#", (0, 1), (1,)),), shard=1)
        s2 = _named_block((OpReturn((1,)),), shard=2)
        planted = Plan((
            Shard(0, s0, _member(1)),
            Shard(1, s1, _member(2)),
            Shard(2, s2, None),
        ))
        check_plan(planted)

    def test_emit_class_refuses_a_continue_cycle(self) -> None:
        """Consolidation: a cycle rule on check_plan reaches emit_class for free."""
        s0 = _named_block((OpApply("+#", (0, 1), (1,)),), shard=0)
        s1 = _named_block((OpApply("+#", (0, 1), (1,)),), shard=1)
        with self.assertRaises(EmitRefusal) as ctx:
            emit_class(
                (s0, s1),
                Path(tempfile.mkdtemp(prefix="jvm-cyc-")),
                continues=(_member(1), _member(0)),
            )
        msg = str(ctx.exception).lower()
        self.assertIn("cycle", msg)
        self.assertIn("0", str(ctx.exception))
        self.assertIn("1", str(ctx.exception))

    def test_continue_skip_is_refused(self) -> None:
        """LOW-E': 0→2 skips a live shard."""
        s0 = _named_block((OpApply("+#", (0, 1), (1,)),), shard=0)
        s1 = _named_block((OpReturn((1,)),), shard=1)
        s2 = _named_block((OpReturn((1,)),), shard=2)
        planted = Plan((
            Shard(0, s0, _member(2)),
            Shard(1, s1, None),
            Shard(2, s2, None),
        ))
        with self.assertRaises(Refusal) as ctx:
            check_plan(planted)
        msg = str(ctx.exception)
        self.assertIn("0", msg)
        self.assertIn("2", msg)

    def test_continue_permutation_is_refused(self) -> None:
        s0 = _named_block((OpApply("+#", (0, 1), (1,)),), shard=0)
        s1 = _named_block((OpReturn((1,)),), shard=1)
        s2 = _named_block((OpApply("+#", (0, 1), (1,)),), shard=2)
        planted = Plan((
            Shard(0, s0, _member(2)),
            Shard(1, s1, None),
            Shard(2, s2, _member(1)),
        ))
        with self.assertRaises(Refusal) as ctx:
            check_plan(planted)
        msg = str(ctx.exception)
        self.assertTrue("2" in msg or "1" in msg, ctx.exception)

    def test_plain_plus_sharded_of_one_module_emits_and_runs(self) -> None:
        """MEDIUM-J: one class, one plain binding and one sharded binding."""
        from lowering.ir import App, Binding, SlotRef
        from lowering.lower import lower

        plain = lower(
            Binding(
                identity="C1Prim.addPrim",
                slots=("a", "b"),
                body=App("+#", (SlotRef("a"), SlotRef("b"))),
            ),
            FROZEN,
        )
        n = N_OVER
        ops: list = [OpApply("+#", (0, 1), (1,)) for _ in range(n)]
        ops.append(OpReturn((1,)))
        big = _named_block(tuple(ops), identity="C1Prim.bigPrim")
        plan = plan_block(big)
        self.assertGreater(len(plan.shards), 1)
        data, binary, members = emit_class(
            (plain,) + plan.blocks,
            self.work / "mixshard",
            self.cp,
            continues=(None,) + tuple(s.continue_to for s in plan.shards),
        )
        dest = self.work / "mixshard" / "run.class"
        dest.write_bytes(data)
        r_add = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", binary,
                "--method", name_entity("C1Prim.addPrim", FROZEN).member_name,
                "--set-long", "0=2",
                "--set-long", "1=3",
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r_add.returncode, 0, r_add.stderr + r_add.stdout)
        self.assertEqual(_field(r_add.stdout, "values"), "5")
        r_big = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(self.cp),
                "ghcjvm.runtime.Launch",
                "--bytes", str(dest),
                "--name", binary,
                "--method", name_entity("C1Prim.bigPrim", FROZEN).member_name,
                "--set-long", "0=1",
                "--set-long", "1=0",
            ],
            capture_output=True, text=True,
        )
        self.assertEqual(r_big.returncode, 0, r_big.stderr + r_big.stdout)
        self.assertEqual(_field(r_big.stdout, "values"), str(n))

    def test_deep_nesting_is_a_typed_refusal(self) -> None:
        from lowering.lower import MAX_EXPR_DEPTH

        ops: tuple = (OpReturn((0,)),)
        for _ in range(MAX_EXPR_DEPTH + 1):
            ops = (OpCase(0, (("__DEFAULT", ops),)),)
        block = _named_block(ops)
        with self.assertRaises(Refusal) as ctx:
            plan_block(block)
        self.assertIn(str(MAX_EXPR_DEPTH), str(ctx.exception))
        with self.assertRaises(EmitRefusal) as ctx:
            emit_block(block, self.work / "deep", self.cp)
        self.assertIn(str(MAX_EXPR_DEPTH), str(ctx.exception))

    def test_four_hundred_nested_cases_is_not_recursion_error(self) -> None:
        ops: tuple = (OpReturn((0,)),)
        for _ in range(400):
            ops = (OpCase(0, (("__DEFAULT", ops),)),)
        block = _named_block(ops)
        try:
            plan_block(block)
        except RecursionError:
            self.fail("RecursionError")
        except Refusal:
            pass


class FinalShardTerminationTests(unittest.TestCase):
    """HIGH-M1: a final shard with joins must not fall through into them."""

    def test_final_shard_body_must_terminate_when_joins_are_present(self) -> None:
        """Reverting the final-shard rule reddens this test."""
        block = _named_block(
            (OpApply("+#", (0, 1), (1,)),),
            joins=(Join("k", (0,), (OpReturn((0,)),)),),
        )
        with self.assertRaises(Refusal) as ctx:
            check_plan(Plan((Shard(0, block, None),)))
        msg = str(ctx.exception).lower()
        self.assertIn("final", msg)
        self.assertIn("join", msg)

    def test_final_shard_fallthrough_case_with_join_is_refused(self) -> None:
        block = _named_block(
            (
                OpApply("+#", (0, 1), (1,)),
                OpCase(1, (("__DEFAULT", (OpApply("+#", (0, 1), (1,)),)),)),
            ),
            joins=(Join("k", (0,), (OpReturn((0,)),)),),
        )
        with self.assertRaises(Refusal) as ctx:
            check_plan(Plan((Shard(0, block, None),)))
        self.assertIn("final", str(ctx.exception).lower())

    def test_final_shard_without_joins_is_left_to_the_verifier(self) -> None:
        """No-join APPLY fall-through is library-verify, not this rule."""
        block = _named_block((OpApply("+#", (0, 1), (1,)),))
        check_plan(Plan((Shard(0, block, None),)))

    def test_emit_block_refuses_final_shard_fallthrough_into_a_join(self) -> None:
        block = _named_block(
            (OpApply("+#", (0, 1), (1,)),),
            joins=(Join("k", (0,), (OpReturn((0,)),)),),
        )
        with self.assertRaises(EmitRefusal) as ctx:
            emit_block(block, Path(tempfile.mkdtemp(prefix="jvm-m1-")) / "x")
        self.assertIn("final", str(ctx.exception).lower())


class CollapsedCaseTagTests(unittest.TestCase):
    """D-043: check_plan and emit refuse CASE tags Long.parseLong collapses."""

    def _collapsed_block(self) -> Block:
        case = OpCase(1, (
            ("1#", (OpReturn((1,)),)),
            ("01#", (OpReturn((1,)),)),
        ))
        return _named_block((case, OpReturn((1,))))

    def _negzero_block(self) -> Block:
        case = OpCase(1, (
            ("-0#", (OpReturn((1,)),)),
            ("0#", (OpReturn((1,)),)),
        ))
        return _named_block((case, OpReturn((1,))))

    def _nested_collapsed_block(self) -> Block:
        inner = OpCase(1, (
            ("1#", (OpReturn((1,)),)),
            ("01#", (OpReturn((1,)),)),
        ))
        outer = OpCase(1, (
            ("5#", (inner, OpReturn((1,)))),
            ("6#", (OpReturn((1,)),)),
        ))
        return _named_block((outer, OpReturn((1,))))

    def _join_collapsed_block(self) -> Block:
        case = OpCase(0, (
            ("1#", (OpReturn((2,)),)),
            ("01#", (OpReturn((2,)),)),
        ))
        return _named_block(
            (OpJump("k", (1,)),),
            joins=(Join("k", (2,), (case, OpReturn((2,)))),),
        )

    def test_check_plan_refuses_collapsed_tags_at_top_level(self) -> None:
        with self.assertRaises(Refusal) as ctx:
            check_plan(Plan((Shard(0, self._collapsed_block(), None),)))
        self.assertIn("duplicate case tag value", str(ctx.exception))

    def test_check_plan_refuses_negzero_collapse(self) -> None:
        with self.assertRaises(Refusal) as ctx:
            check_plan(Plan((Shard(0, self._negzero_block(), None),)))
        self.assertIn("duplicate case tag value", str(ctx.exception))

    def test_check_plan_refuses_collapsed_tags_in_a_nested_case(self) -> None:
        with self.assertRaises(Refusal) as ctx:
            check_plan(Plan((Shard(0, self._nested_collapsed_block(), None),)))
        self.assertIn("duplicate case tag value", str(ctx.exception))

    def test_check_plan_refuses_collapsed_tags_in_a_join_body(self) -> None:
        with self.assertRaises(Refusal) as ctx:
            check_plan(Plan((Shard(0, self._join_collapsed_block(), None),)))
        self.assertIn("duplicate case tag value", str(ctx.exception))

    def test_emit_block_refuses_collapsed_tags(self) -> None:
        with self.assertRaises(EmitRefusal) as ctx:
            emit_block(
                self._collapsed_block(),
                Path(tempfile.mkdtemp(prefix="jvm-d043-")) / "x",
            )
        self.assertIn("duplicate case tag value", str(ctx.exception))

    def test_emit_class_refuses_collapsed_tags_in_a_join_body(self) -> None:
        block = self._join_collapsed_block()
        with self.assertRaises(EmitRefusal) as ctx:
            emit_class(
                (block,),
                Path(tempfile.mkdtemp(prefix="jvm-d043j-")) / "x",
                None,
                continues=(None,),
            )
        self.assertIn("duplicate case tag value", str(ctx.exception))


class DuplicateJoinLabelTests(unittest.TestCase):
    """D-044: duplicate join labels pass set membership but bind first."""

    def _dup_join_block(self) -> Block:
        return _named_block(
            (OpJump("k", (1,)),),
            joins=(
                Join("k", (2,), (OpReturn((2,)),)),
                Join("k", (2,), (OpReturn((2,)),)),
            ),
        )

    def test_check_plan_refuses_duplicate_join_labels(self) -> None:
        """Both bodies terminate, so only the duplicate label fires."""
        with self.assertRaises(Refusal) as ctx:
            check_plan(Plan((Shard(0, self._dup_join_block(), None),)))
        self.assertIn("duplicate join binder", str(ctx.exception))

    def test_emit_block_refuses_duplicate_join_labels(self) -> None:
        with self.assertRaises(EmitRefusal) as ctx:
            emit_block(
                self._dup_join_block(),
                Path(tempfile.mkdtemp(prefix="jvm-d044-")) / "x",
            )
        self.assertIn("duplicate join binder", str(ctx.exception))

    def test_emit_class_refuses_duplicate_join_labels(self) -> None:
        block = self._dup_join_block()
        with self.assertRaises(EmitRefusal) as ctx:
            emit_class(
                (block,),
                Path(tempfile.mkdtemp(prefix="jvm-d044c-")) / "x",
                None,
                continues=(None,),
            )
        self.assertIn("duplicate join binder", str(ctx.exception))


class UnusedJoinTests(unittest.TestCase):
    def test_unused_join_that_does_not_fit_is_dropped(self) -> None:
        """Empty-bodied final shard used to fall into the unused join.

        The unused join must fit as a shard of its own (so reverting the
        drop is not a SPLIT_BLOCK_MAX refusal of a 35840-byte join) but
        not fit merged into the last group.
        """
        from split.plan import _group_cost

        n = N_OVER
        ops = [OpApply("+#", (0, 1), (1,)) for _ in range(n)]
        ops.append(OpReturn((1,)))
        n_join = SPLIT_BLOCK_MAX // 48
        fat = tuple(
            [OpApply("+#", (0, 1), (1,)) for _ in range(n_join)]
            + [OpReturn((1,))]
        )
        unused = Join("unused", (0,), fat)
        self.assertLessEqual(
            _group_cost([], (unused,), False), SPLIT_BLOCK_MAX, "join must fit alone"
        )
        block = _named_block(tuple(ops), joins=(unused,))
        plan = plan_block(block)
        self.assertGreater(len(plan.shards), 1)
        for s in plan.shards:
            self.assertTrue(s.block.body, f"empty shard {s.index}")
            self.assertNotIn("unused", {j.label for j in s.block.joins})
        work = Path(tempfile.mkdtemp(prefix="jvm-dropj-"))
        cp = compile_skeleton(work / "cp")
        data, binary, members = emit_class(
            plan.blocks,
            work / "drop",
            cp,
            continues=tuple(s.continue_to for s in plan.shards),
        )
        dest = work / "drop.class"
        dest.write_bytes(data)
        r = subprocess.run(
            [
                JAVA, "-Xverify:all", "-cp", str(cp),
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
        self.assertEqual(_field(r.stdout, "values"), str(n))


class UnsplitShardIndexTests(unittest.TestCase):
    def test_unsplit_nonzero_shard_message_expects_s0(self) -> None:
        """LOW-P: emit_block of lower(..., shard=3) must name the mismatch."""
        block = lower(
            Binding(
                identity="C1Prim.addPrim",
                slots=("a", "b"),
                body=App("+#", (SlotRef("a"), SlotRef("b"))),
            ),
            FROZEN,
            shard=3,
        )
        with self.assertRaises(EmitRefusal) as ctx:
            emit_block(block, Path(tempfile.mkdtemp(prefix="jvm-s3-")) / "x")
        msg = str(ctx.exception)
        self.assertIn("not dense", msg)
        self.assertIn("3", msg)
        self.assertIn("expects shard 0", msg)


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

    def test_case_tags_are_pool_constants(self) -> None:
        """Control: 23 unique CASE tags under-shot POOL_BASE+POOL_PER_SHARD=72.

        22 tags: actual pool 71 (margin +1). 23 tags: actual 73 (margin -1)
        because emitCase does ldc2_w of each tag as CONSTANT_Long (two
        pool slots, JVMS §4.4.5) and estimate_pool only counted OpLit.
        """
        n = 23
        alts = tuple((f"{i}#", (OpReturn((1,)),)) for i in range(n)) + (
            ("__DEFAULT", (OpReturn((2,)),)),
        )
        named = name_entity("C1Prim.addPrim", FROZEN)
        block = Block(
            identity="C1Prim.addPrim",
            name=named.qualified,
            params=(0, 1, 2),
            body=(OpCase(0, alts),),
        )
        work = Path(tempfile.mkdtemp(prefix="jvm-est-case-pool-"))
        cp = compile_skeleton(work / "cp")
        data, _b, member = emit_block(block, work / "case", cp)
        sizes = inspect_sizes(data, work / "sz", cp)
        plan = Plan((Shard(0, block, None),))
        self.assertGreaterEqual(
            estimate_block(block),
            sizes[member],
            f"code estimate {estimate_block(block)} < {sizes[member]}",
        )
        self.assertGreaterEqual(
            estimate_pool(plan),
            sizes["pool"],
            f"pool estimate {estimate_pool(plan)} < actual {sizes['pool']} "
            f"(n_tags={n})",
        )

    def test_ldc_slot_indices_are_pool_constants(self) -> None:
        """Control: loadInt uses ldc past sipush; those Integers were uncounted.

        Slot 32768 does not fit in a signed short, so Emit.loadInt emits
        ldc CONSTANT_Integer (JVMS §4.4.4, one pool slot). A 50-arg JUMP
        at 32768.. plus 50 join params is 100 unique Integers. Observed
        pool 139 against estimate 72 (margin -67) before the fix.
        """
        n = 50
        args = tuple(range(32768, 32768 + n))
        params = tuple(range(32768 + n, 32768 + 2 * n))
        named = name_entity("C1Prim.addPrim", FROZEN)
        block = Block(
            identity="C1Prim.addPrim",
            name=named.qualified,
            params=(0,),
            body=(OpJump("k", args),),
            joins=(Join("k", params, (OpReturn((params[0],)),)),),
        )
        work = Path(tempfile.mkdtemp(prefix="jvm-est-ldc-pool-"))
        cp = compile_skeleton(work / "cp")
        data, _b, member = emit_block(block, work / "jmp", cp)
        sizes = inspect_sizes(data, work / "sz", cp)
        plan = Plan((Shard(0, block, None),))
        self.assertGreaterEqual(
            estimate_block(block),
            sizes[member],
            f"code estimate {estimate_block(block)} < {sizes[member]}",
        )
        self.assertGreaterEqual(
            estimate_pool(plan),
            sizes["pool"],
            f"pool estimate {estimate_pool(plan)} < actual {sizes['pool']} "
            f"(n_args={n} ldc-range slots)",
        )


class ExhaustiveEstimateBoundTests(unittest.TestCase):
    """AC4: estimate_block / estimate_pool upper-bound emit for every IR op.

    Forms come from ``lowering.ir.Op`` and ``ADMITTED_FORMS``, not from
    a list copied out of this file. A new Op constructor without a
    fixture fails ``test_ir_op_union_is_exactly_the_fixture_set``. A
    new admitted APPLY form without an explicit COST_APPLY entry fails
    ``test_every_admitted_apply_form_has_an_explicit_cost``.

    Does NOT cover:

    * emitting ``MAX_EXPR_DEPTH=4096`` nested case (a lowering refusal
      bound; that tree exceeds METHOD_CODE_MAX);
    * class-level pool sharding / renaming (naming/ is frozen);
    * Java-stack depth of chained shard ``invokestatic``;
    * forms outside R4.1 (Float#, Word#, algebraic data);
    * StackMapTable (not part of ``code_length``);
    * a hostile ``OpApply`` form not in ADMITTED_FORMS (the emitter
      refuses; the COST_APPLY default of 64 is not a measured bound).

    N enumerated cases are coverage, not a rate -- the rule of three needs
    independent draws, and these are chosen. They never prove the
    estimator correct. Dimensions not varied: UTF-8 length of the
    generated class name, multi-binding class pool sharing, ``goto_w``
    vs ``goto`` (offsets in these fixtures fit a signed short).
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.work = Path(tempfile.mkdtemp(prefix="jvm-est-exh-"))
        cls.cp = compile_skeleton(cls.work / "cp")

    def _block(
        self,
        ops: tuple,
        joins: tuple = (),
        params: tuple = (0, 1),
        identity: str = "C1Prim.addPrim",
    ) -> Block:
        named = name_entity(identity, FROZEN)
        return Block(
            identity=identity,
            name=named.qualified,
            params=params,
            body=ops,
            joins=joins,
        )

    def _check(self, label: str, block: Block, continue_to: str | None = None) -> None:
        est = estimate_block(block)
        if continue_to:
            est += COST_CONTINUE
            nxt = name_entity(block.identity, FROZEN, 1)
            rest = Block(
                identity=block.identity,
                name=nxt.qualified,
                params=block.params,
                body=(OpReturn((0,)),),
            )
            data, _b, members = emit_class(
                (block, rest),
                self.work / label,
                self.cp,
                continues=(continue_to, None),
            )
            member = members[0]
            plan = Plan((
                Shard(0, block, continue_to),
                Shard(1, rest, None),
            ))
        else:
            data, _b, member = emit_block(block, self.work / label, self.cp)
            plan = Plan((Shard(0, block, None),))
        sizes = inspect_sizes(data, self.work / (label + "-sz"), self.cp)
        pool_est = estimate_pool(plan)
        self.assertGreaterEqual(
            est,
            sizes[member],
            f"{label}: code estimate {est} < actual {sizes[member]} "
            f"(margin {est - sizes[member]}) {sizes}",
        )
        self.assertGreaterEqual(
            pool_est,
            sizes["pool"],
            f"{label}: pool estimate {pool_est} < actual {sizes['pool']} "
            f"(margin {pool_est - sizes['pool']}) {sizes}",
        )

    def test_every_admitted_apply_form_has_an_explicit_cost(self) -> None:
        self.assertEqual(set(COST_APPLY), set(ADMITTED_FORMS))

    def test_ir_op_union_is_exactly_the_fixture_set(self) -> None:
        self.assertEqual(
            frozenset(Op.__args__),
            frozenset({OpApply, OpUnbox, OpLit, OpJump, OpReturn, OpCase}),
        )

    def test_estimate_bounds_every_enumerated_form(self) -> None:
        cases: list[tuple[str, Block]] = []
        sipush = 200
        for form in sorted(ADMITTED_FORMS):
            nargs = FORM_ARITY[form]
            nwidth = FORM_WIDTH[form]
            args = tuple(range(nargs))
            dests = tuple(range(nargs, nargs + nwidth))
            cases.append((
                f"APPLY {form} small",
                self._block(
                    (OpApply(form, args, dests), OpReturn(dests)),
                    params=tuple(range(max(nargs, 1))),
                ),
            ))
            wargs = tuple(range(sipush, sipush + nargs))
            wdests = tuple(range(sipush + nargs, sipush + nargs + nwidth))
            cases.append((
                f"APPLY {form} sipush",
                self._block(
                    (OpApply(form, wargs, wdests), OpReturn(wdests)),
                    params=(0,),
                ),
            ))
        for form in ("I#", "D#"):
            cases.append((
                f"UNBOX {form} small",
                self._block((OpUnbox(form, 0, 1), OpReturn((1,))), params=(0,)),
            ))
            cases.append((
                f"UNBOX {form} sipush",
                self._block(
                    (OpUnbox(form, sipush, sipush + 1), OpReturn((sipush + 1,))),
                    params=(0,),
                ),
            ))
        cases.append((
            "LIT int small",
            self._block((OpLit("0#", 0), OpReturn((0,))), params=()),
        ))
        cases.append((
            "LIT int sipush dest",
            self._block((OpLit("0#", sipush), OpReturn((sipush,))), params=()),
        ))
        cases.append((
            "LIT long min",
            self._block(
                (OpLit("-9223372036854775808#", sipush), OpReturn((sipush,))),
                params=(),
            ),
        ))
        cases.append((
            "LIT double corpus",
            self._block((OpLit("2.0#", sipush), OpReturn((sipush,))), params=()),
        ))
        nlit = 80
        cases.append((
            "LIT unique-80",
            self._block(
                tuple(OpLit(f"{i}#", i) for i in range(nlit)) + (OpReturn((0,)),),
                params=(),
            ),
        ))
        cases.append((
            "JUMP 1-arg small",
            self._block(
                (OpJump("k", (0,)),),
                joins=(Join("k", (1,), (OpReturn((1,)),)),),
                params=(0,),
            ),
        ))
        n86 = 86  # 3*n > 255 → wide astore
        args86 = tuple(range(128, 128 + n86))
        par86 = tuple(range(128 + n86, 128 + 2 * n86))
        cases.append((
            "JUMP 86-arg wide-local",
            self._block(
                (OpJump("k", args86),),
                joins=(Join("k", par86, (OpReturn((par86[0],)),)),),
                params=(0,),
            ),
        ))
        n300 = 300
        args300 = tuple(range(128, 128 + n300))
        par300 = tuple(range(128 + n300, 128 + 2 * n300))
        cases.append((
            "JUMP 300-arg sipush",
            self._block(
                (OpJump("k", args300),),
                joins=(Join("k", par300, (OpReturn((par300[0],)),)),),
                params=tuple(range(128 + 2 * n300)),
            ),
        ))
        n50 = 50
        args50 = tuple(range(32768, 32768 + n50))
        par50 = tuple(range(32768 + n50, 32768 + 2 * n50))
        cases.append((
            "JUMP 50-arg ldc-slot",
            self._block(
                (OpJump("k", args50),),
                joins=(Join("k", par50, (OpReturn((par50[0],)),)),),
                params=(0,),
            ),
        ))
        cases.append((
            "JUMP permute-2",
            self._block(
                (OpJump("k", (1, 0)),),
                joins=(Join("k", (0, 1), (OpReturn((0,)),)),),
                params=(0, 1),
            ),
        ))
        cases.append((
            "RETURN 0",
            self._block((OpReturn(()),), params=()),
        ))
        cases.append((
            "RETURN 1",
            self._block((OpReturn((0,)),), params=(0,)),
        ))
        cases.append((
            "RETURN 50-sipush",
            self._block((OpReturn(tuple(range(200, 250))),), params=(0,)),
        ))
        cases.append((
            "CASE 2-sum small",
            self._block(
                (OpCase(0, (
                    ("0#", (OpReturn((1,)),)),
                    ("__DEFAULT", (OpReturn((2,)),)),
                )),),
                params=(0, 1, 2),
            ),
        ))
        cases.append((
            "CASE no-default",
            self._block(
                (OpCase(0, (
                    ("0#", (OpReturn((1,)),)),
                    ("1#", (OpReturn((2,)),)),
                )),),
                params=(0, 1, 2),
            ),
        ))
        cases.append((
            "CASE default-only",
            self._block(
                (OpCase(0, (("__DEFAULT", (OpReturn((0,)),)),)),),
                params=(0,),
            ),
        ))
        cases.append((
            "CASE fallthrough-alts",
            self._block(
                (OpCase(0, (
                    ("0#", (OpApply("+#", (0, 1), (1,)),)),
                    ("__DEFAULT", (OpApply("+#", (0, 1), (1,)),)),
                )),),
                params=(0, 1),
            ),
        ))
        n_tags = 40
        alts40 = tuple((f"{i}#", (OpReturn((1,)),)) for i in range(n_tags)) + (
            ("__DEFAULT", (OpReturn((2,)),)),
        )
        cases.append((
            "CASE 40-tags sipush",
            self._block((OpCase(sipush, alts40),), params=(0, 1, 2)),
        ))
        inner = OpCase(1, (
            ("0#", (OpReturn((2,)),)),
            ("__DEFAULT", (OpReturn((3,)),)),
        ))
        cases.append((
            "CASE nested-2",
            self._block(
                (OpCase(0, (
                    ("0#", (inner,)),
                    ("__DEFAULT", (OpReturn((4,)),)),
                )),),
                params=(0, 1, 2, 3, 4),
            ),
        ))
        nested: tuple = (OpReturn((0,)),)
        for _ in range(16):
            nested = (
                OpCase(0, (("0#", nested), ("__DEFAULT", (OpReturn((0,)),)))),
            )
        cases.append((
            "CASE nested-16",
            self._block(nested, params=(0,)),
        ))
        cases.append((
            "MIXED kitchen-sink",
            self._block(
                (
                    OpLit("7#", 3),
                    OpApply("+#", (0, 3), (4,)),
                    OpApply("I#", (4,), (5,)),
                    OpUnbox("I#", 5, 6),
                    OpCase(6, (
                        ("0#", (OpJump("k", (6,)),)),
                        ("__DEFAULT", (OpReturn((6,)),)),
                    )),
                ),
                joins=(Join("k", (7,), (OpReturn((7,)),)),),
                params=(0, 1, 2),
            ),
        ))
        for label, block in cases:
            with self.subTest(label=label):
                self._check(label, block)
        with self.subTest(label="CONTINUE + RETURN"):
            self._check(
                "CONTINUE + RETURN",
                self._block((OpReturn((0,)),), params=(0,)),
                continue_to="addPrim$s1",
            )


class ClassPoolTests(unittest.TestCase):
    def test_nested_cases_do_not_recursion_error_the_class_pool(self) -> None:
        """R09: emit_class charges the class pool before encode. Iterative."""
        ops: tuple = (OpReturn((0,)),)
        for _ in range(400):
            ops = (OpCase(0, (("__DEFAULT", ops),)),)
        named = name_entity("C1Prim.addPrim", FROZEN)
        block = Block(
            identity="C1Prim.addPrim",
            name=named.qualified,
            params=(0,),
            body=ops,
        )
        try:
            estimate_class_pool((block,))
        except RecursionError:
            self.fail("estimate_class_pool RecursionError on nested CASE")

    def test_two_bindings_cannot_overflow_the_shared_class_pool(self) -> None:
        """R09: per-identity plans can each look legal while the class overflows."""
        n = 18000

        def lit_block(identity: str, start: int) -> Block:
            ops = tuple(OpLit(f"{start + i}#", 0) for i in range(n)) + (OpReturn((0,)),)
            named = name_entity(identity, FROZEN)
            return Block(
                identity=identity,
                name=named.qualified,
                params=(0,),
                body=ops,
            )

        a = lit_block("C1Prim.addPrim", 0)
        b = lit_block("C1Prim.int2Double", n)
        each = estimate_pool(Plan((Shard(0, a, None),)))
        combined = estimate_class_pool((a, b))
        self.assertLessEqual(each, POOL_MAX)
        self.assertGreater(combined, POOL_MAX)
        with self.assertRaises(EmitRefusal) as ctx:
            emit_class((a, b), Path(tempfile.mkdtemp(prefix="jvm-r09-")))
        self.assertIn("POOL_MAX", str(ctx.exception))


class SharedRecursionGuardTests(unittest.TestCase):
    """D-012: one process-wide limit shared by validate/lower/plan/emit.

    A nested or overlapping caller must never lower the limit while
    another raised caller is still active; the entry baseline returns
    only when the last active caller exits.
    """

    def test_nested_guards_restore_baseline_only_at_last_exit(self) -> None:
        from recursion_guard import raised_recursion

        baseline = sys.getrecursionlimit()
        with raised_recursion(50000):
            self.assertGreaterEqual(sys.getrecursionlimit(), 50000)
            with raised_recursion(60000):
                self.assertGreaterEqual(sys.getrecursionlimit(), 60000)
            self.assertGreaterEqual(sys.getrecursionlimit(), 50000)
        self.assertEqual(sys.getrecursionlimit(), baseline)

    def test_interleaved_guards_keep_limit_until_both_exit(self) -> None:
        """Overlapping (non-nested) entry/exit order must not lower early."""
        from recursion_guard import raised_recursion

        baseline = sys.getrecursionlimit()
        first = raised_recursion(50000)
        second = raised_recursion(60000)
        first.__enter__()
        second.__enter__()
        try:
            self.assertGreaterEqual(sys.getrecursionlimit(), 60000)
            first.__exit__(None, None, None)
            self.assertGreaterEqual(sys.getrecursionlimit(), 50000)
        finally:
            second.__exit__(None, None, None)
        self.assertEqual(sys.getrecursionlimit(), baseline)

    def test_validate_and_backend_guards_share_one_limit(self) -> None:
        """validate's guard and the backend guard interleave safely."""
        import pathlib

        root = pathlib.Path(__file__).resolve().parent.parent.parent
        if str(root) not in sys.path:
            sys.path.insert(0, str(root))
        from jstg2.validate import _deep_recursion  # noqa: E402
        from recursion_guard import raised_recursion  # noqa: E402

        baseline = sys.getrecursionlimit()
        outer = _deep_recursion()
        inner = raised_recursion(41460)
        outer.__enter__()
        inner.__enter__()
        try:
            self.assertGreaterEqual(sys.getrecursionlimit(), 100000)
            outer.__exit__(None, None, None)
            self.assertGreaterEqual(sys.getrecursionlimit(), 41460)
        finally:
            inner.__exit__(None, None, None)
        self.assertEqual(sys.getrecursionlimit(), baseline)

    def test_deep_exit_keeps_baseline_for_next_guard(self) -> None:
        """A failed restore must not lose the true baseline.

        Exiting the outermost guard from a frame deeper than the
        baseline allows raises ``RecursionError`` on
        ``setrecursionlimit(baseline)``: the raised limit stays in
        effect and ``state[2]`` must retain the original baseline so
        a subsequent shallow ``with raised_recursion(...)`` restores
        ``sys.getrecursionlimit()`` back to it.
        """
        import recursion_guard as guard_mod

        baseline = sys.getrecursionlimit()
        state = guard_mod._recursion_state()
        self.assertEqual(state[1], [])
        raised = baseline + 10000
        depth = baseline + 2000
        guard = guard_mod.raised_recursion(raised)
        guard.__enter__()
        try:
            self.assertGreaterEqual(sys.getrecursionlimit(), raised)

            def deep(n: int):
                if n <= 0:
                    guard.__exit__(None, None, None)
                    return (
                        sys.getrecursionlimit(),
                        guard_mod._recursion_state()[2],
                    )
                return deep(n - 1)

            limit_at_depth, pending = deep(depth)
        finally:
            self.assertEqual(guard_mod._recursion_state()[1], [])
        # The restore refused: the raised limit is still in effect and
        # the pending baseline survived for the next outermost exit.
        self.assertGreaterEqual(limit_at_depth, raised)
        self.assertEqual(pending, baseline)
        self.assertEqual(guard_mod._recursion_state()[2], baseline)
        with guard_mod.raised_recursion(baseline):
            self.assertEqual(sys.getrecursionlimit(), baseline)
        self.assertEqual(sys.getrecursionlimit(), baseline)
        self.assertIsNone(guard_mod._recursion_state()[2])

    def test_guard_copies_never_drift(self) -> None:
        """``recursion_guard`` and ``validate`` guards stay identical."""
        import inspect
        import pathlib

        root = pathlib.Path(__file__).resolve().parent.parent.parent
        if str(root) not in sys.path:
            sys.path.insert(0, str(root))
        import jstg2.validate as validate_mod  # noqa: E402
        import recursion_guard as guard_mod  # noqa: E402

        self.assertEqual(
            inspect.getsource(guard_mod.raised_recursion),
            inspect.getsource(validate_mod.raised_recursion),
        )


class EmitLimitOrderTests(unittest.TestCase):
    """D-023: emit_class raises the limit before the recursive plan checks."""

    def _deep_block(self, depth: int) -> Block:
        ops: tuple = (OpJump("k", (1,)),)
        for _ in range(depth):
            ops = (OpCase(0, (("__DEFAULT", ops),)),)
        return _named_block(
            ops,
            joins=(Join("k", (2,), (OpReturn((2,)),)),),
        )

    def test_deep_nest_with_join_passes_identity_checks_under_guard(self) -> None:
        """A deep single-alt OpCase nest with a join, checked through
        _check_plans_by_identity: RecursionError is not a refusal."""
        from emit.emit import _check_plans_by_identity  # noqa: E402
        from lowering.lower import MAX_EXPR_DEPTH  # noqa: E402
        from recursion_guard import raised_recursion  # noqa: E402

        depth = 1500
        self.assertGreater(depth, sys.getrecursionlimit())
        self.assertLess(depth, MAX_EXPR_DEPTH)
        block = self._deep_block(depth)
        with raised_recursion(MAX_EXPR_DEPTH * 10 + 500):
            _check_plans_by_identity((block,), (None,))

    def test_emit_class_raises_limit_before_plan_checks(self) -> None:
        """The checks must observe the raised limit, not the ambient one."""
        import emit.emit as emit_mod  # noqa: E402
        from lowering.lower import MAX_EXPR_DEPTH  # noqa: E402

        seen: dict = {}
        orig = emit_mod._check_plans_by_identity

        def spy(blocks, continues):
            seen["limit"] = sys.getrecursionlimit()
            raise emit_mod.Refusal("stop-after-spy")

        emit_mod._check_plans_by_identity = spy
        try:
            block = _named_block((OpReturn((0,)),))
            with self.assertRaises(emit_mod.Refusal):
                emit_mod.emit_class(
                    (block,), Path(tempfile.mkdtemp(prefix="jvm-d023-"))
                )
        finally:
            emit_mod._check_plans_by_identity = orig
        self.assertGreaterEqual(seen["limit"], MAX_EXPR_DEPTH * 10 + 500)


class InstalledValidatorIsolationTests(unittest.TestCase):
    """Fable hardening: the installed validator needs no backend.

    ``make install-demo`` copies only ``jstg2/*.py`` (no ``backend/``
    directory), so ``jstg2/validate.py`` must neither import
    ``recursion_guard`` nor mutate ``sys.path`` (the old fallback
    inserted the repo-root ``backend/`` and shadowed the repo-root
    ``tests`` namespace package). The guard state lives on
    ``sys.__dict__`` so ``jstg2.validate``, ``recursion_guard`` and
    ``backend.recursion_guard`` share one lock and active-caller stack.
    """

    def test_installed_jstg2_imports_without_backend(self) -> None:
        """A lone copy of ``jstg2/*.py`` imports with no backend around."""
        repo = Path(__file__).resolve().parent.parent.parent
        src = (repo / "jstg2" / "validate.py").read_text(encoding="utf-8")
        self.assertNotIn("from recursion_guard import", src)
        self.assertNotIn("import recursion_guard", src)
        self.assertNotIn("sys.path.insert", src)
        work = Path(tempfile.mkdtemp(prefix="jvm-jstg2-installed-"))
        pkg = work / "jstg2"
        pkg.mkdir()
        for src_file in sorted((repo / "jstg2").glob("*.py")):
            if src_file.name.startswith("test_"):
                continue
            (pkg / src_file.name).write_bytes(src_file.read_bytes())
        env = dict(os.environ)
        kept = [
            entry
            for entry in env.get("PYTHONPATH", "").split(":")
            if entry and "backend" not in entry
        ]
        env["PYTHONPATH"] = ":".join([str(work)] + kept)
        proc = subprocess.run(
            [sys.executable, "-B", "-c", "import jstg2.validate"],
            capture_output=True,
            text=True,
            cwd=str(work),
            env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_validate_import_keeps_sys_path_and_tests_importable(self) -> None:
        """No ``backend`` entry appears; the ``tests`` tree still imports.

        The repo-root ``tests/`` tree is a namespace package, so any
        ``backend/`` entry on ``sys.path`` would resolve ``tests`` to
        ``backend/tests`` instead. This runs in a clean interpreter
        from the repo root (no ``backend`` on ``sys.path``): importing
        ``jstg2.validate`` must leave ``sys.path`` alone and
        ``tests.primops.reg_suite`` must still import beside it.
        """
        import pathlib

        root = pathlib.Path(__file__).resolve().parent.parent.parent
        if str(root) not in sys.path:
            sys.path.insert(0, str(root))
        before = list(sys.path)
        import jstg2.validate  # noqa: E402
        self.assertEqual(list(sys.path), before)
        env = dict(os.environ)
        kept = [
            entry
            for entry in env.get("PYTHONPATH", "").split(":")
            if entry and "backend" not in entry
        ]
        env["PYTHONPATH"] = ":".join(kept)
        proc = subprocess.run(
            [
                sys.executable,
                "-B",
                "-c",
                "import sys, jstg2.validate; "
                "assert not any('backend' in entry for entry in sys.path), sys.path; "
                "import tests.primops.reg_suite; "
                "print('ok')",
            ],
            capture_output=True,
            text=True,
            cwd=str(root),
            env=env,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("ok", proc.stdout)

    def test_validate_and_backend_guards_share_sys_dict_state(self) -> None:
        """Interleaved guards share one lock/refcount on ``sys``."""
        import pathlib

        root = pathlib.Path(__file__).resolve().parent.parent.parent
        if str(root) not in sys.path:
            sys.path.insert(0, str(root))
        import backend.recursion_guard as qualified_guard  # noqa: E402
        import jstg2.validate as validate_mod  # noqa: E402
        import recursion_guard as guard_mod  # noqa: E402

        self.assertIs(
            validate_mod._recursion_state(), guard_mod._recursion_state()
        )
        self.assertIs(
            qualified_guard._recursion_state(), guard_mod._recursion_state()
        )
        baseline = sys.getrecursionlimit()
        outer = validate_mod.raised_recursion(baseline + 1000)
        inner = guard_mod.raised_recursion(baseline + 2000)
        outer.__enter__()
        try:
            state = sys._ghc_jvm_recursion_state
            self.assertEqual(len(state[1]), 1)
            inner.__enter__()
            try:
                self.assertIs(sys._ghc_jvm_recursion_state, state)
                self.assertEqual(len(state[1]), 2)
                self.assertGreaterEqual(
                    sys.getrecursionlimit(), baseline + 2000
                )
            finally:
                # Exiting the outer first must not lower the limit
                # while the inner caller is still active.
                outer.__exit__(None, None, None)
                self.assertGreaterEqual(
                    sys.getrecursionlimit(), baseline + 2000
                )
                self.assertEqual(len(state[1]), 1)
        finally:
            inner.__exit__(None, None, None)
        self.assertEqual(sys.getrecursionlimit(), baseline)
        self.assertEqual(sys._ghc_jvm_recursion_state[1], [])
        self.assertIsNone(sys._ghc_jvm_recursion_state[2])


if __name__ == "__main__":
    unittest.main()
