#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Split a Block into shards by planning over the IR, never by emit-retry.

Budgets are Goal 0001's, restated not re-derived
(GOAL-0001-EXPERIMENT-CONTRACT.md, GOAL-0004-JVM-IR-AND-BLOCK-ABI.md §4):

    method code max        65535
    constant pool max      65535
    split block max bytes  8000

Op costs are conservative upper bounds on emitted bytecode so a shard
that fits the estimate fits the budget. If an estimate were low, the
emitted method could exceed 8000 and the freeze forbids catching that
and retrying.

Join binders are block-local (ABI §3). A JUMP's target join lives in
the same shard as the JUMP. Continuation across shards is a JVM call
the emitter consumes, not a join.

Uncovered (GOAL-0004-FREEZE.md §2):

* A single CASE or a single join body whose estimate exceeds 8000.
  v1 cases are two small alts; the adversarial input is a long
  straight APPLY chain.
* Class-level pool sharding that would need a new class name
  (naming/ is frozen). A plan whose pool estimate exceeds 65535 is
  refused, not renamed.
* Java-stack depth of chained shard invokes. A later dispatcher is
  the trampoline; this pass chains ``invokestatic`` (the spike's
  nested-call shape, not its run()-trampoline).
* Two consecutive fall-through CASEs, each under SPLIT_BLOCK_MAX.
  The planner peels a trailing fall-through CASE off a non-final
  shard but will not empty a shard, so a CASE that is itself a
  shard still ends the non-final group. check_plan refuses
  ``shard N ends on a fall-through CASE``. Placing that shape is
  a governor decision.
"""
from __future__ import annotations

from dataclasses import dataclass

from lowering.ir import (  # noqa: F401
    terminates,
    Block,
    Join,
    Op,
    OpApply,
    OpCase,
    OpJump,
    OpLit,
    OpReturn,
    OpUnbox,
)
from naming.names import name_entity, parse_qualified
from lowering.lower import MAX_EXPR_DEPTH, _check_case_tag, _int_hash_as_java_long

METHOD_CODE_MAX = 65535
POOL_MAX = 65535
SPLIT_BLOCK_MAX = 8000

# Upper bounds on emitted bytes, not measurements.
COST_APPLY: dict[str, int] = {
    "+#": 48,
    "+##": 48,
    "I#": 64,
    "D#": 64,
    "(#,#)": 80,
    "int2Double#": 48,
    "word2Int#": 48,
}
COST_UNBOX = 48
COST_LIT = 24
COST_JUMP_BASE = 8
# copySlot: 4×loadInt (sipush=3) + 4×aload_0 + 4×invoke = 28. 32 is the bound.
COST_COPY_SLOT = 32
# emitJump parallel-move per arg (save long+obj, write long+obj, wide stores).
COST_JUMP_ARG = 48
COST_RETURN_BASE = 8
COST_ADD_RESULT = 16
COST_CASE_BASE = 48
COST_SWITCH_CASE = 16
COST_CONTINUE = 16
COST_OVERHEAD = 8
POOL_BASE = 64
POOL_PER_SHARD = 8
# CONSTANT_Long / CONSTANT_Double occupy two pool entries (JVMS §4.4.5).
# OpLit and non-DEFAULT CASE tags both become ldc2_w of one of those.
POOL_PER_LIT = 2
# loadInt: iconst / bipush / sipush use no pool; past a signed short it
# emits ldc CONSTANT_Integer (JVMS §4.4.4), one entry per unique value.
POOL_PER_LDC_INT = 1


class Refusal(ValueError):
    """Planning declined. Not a crash, and not an emit-retry."""


@dataclass(frozen=True)
class Shard:
    index: int
    block: Block
    continue_to: str | None


@dataclass(frozen=True)
class Plan:
    shards: tuple[Shard, ...]

    @property
    def blocks(self) -> tuple[Block, ...]:
        return tuple(s.block for s in self.shards)


def estimate_op(op: Op) -> int:
    if isinstance(op, OpApply):
        return COST_APPLY.get(op.form, 64)
    if isinstance(op, OpUnbox):
        return COST_UNBOX
    if isinstance(op, OpLit):
        return COST_LIT
    if isinstance(op, OpJump):
        return COST_JUMP_BASE + COST_JUMP_ARG * len(op.args)
    if isinstance(op, OpReturn):
        return COST_RETURN_BASE + COST_ADD_RESULT * len(op.slots)
    if isinstance(op, OpCase):
        n = COST_CASE_BASE + COST_SWITCH_CASE * len(op.alts)
        for _tag, body in op.alts:
            n += estimate_ops(body)
        return n
    raise Refusal(f"no cost for {type(op).__name__}")


def estimate_ops(ops: tuple[Op, ...]) -> int:
    return sum(estimate_op(op) for op in ops)


def estimate_block(block: Block) -> int:
    n = COST_OVERHEAD + estimate_ops(block.body)
    for j in block.joins:
        n += estimate_ops(j.body)
    return n


def jump_targets(ops: tuple[Op, ...]) -> tuple[str, ...]:
    """Iterative. RecursionError is not a refusal."""
    out: list[str] = []
    stack: list[tuple[Op, ...]] = [ops]
    while stack:
        xs = stack.pop()
        for op in xs:
            if isinstance(op, OpJump):
                if op.label not in out:
                    out.append(op.label)
            elif isinstance(op, OpCase):
                for _tag, body in op.alts:
                    stack.append(body)
    return tuple(out)


def _cluster_labels(start: str, joins_by: dict[str, Join]) -> tuple[str, ...]:
    out: list[str] = []
    seen: set[str] = set()
    queue: list[str] = [start]
    while queue:
        lab = queue.pop(0)
        if lab in seen:
            continue
        if lab not in joins_by:
            raise Refusal(f"jump to unknown join {lab}")
        seen.add(lab)
        out.append(lab)
        for t in jump_targets(joins_by[lab].body):
            if t not in seen:
                queue.append(t)
    return tuple(out)


def _joins_needed(ops: list[Op], block: Block) -> tuple[Join, ...]:
    joins_by = {j.label: j for j in block.joins}
    labels: list[str] = []
    for t in jump_targets(tuple(ops)):
        for lab in _cluster_labels(t, joins_by):
            if lab not in labels:
                labels.append(lab)
    need = set(labels)
    return tuple(j for j in block.joins if j.label in need)


def _group_cost(ops: list[Op], joins: tuple[Join, ...], continuing: bool) -> int:
    n = COST_OVERHEAD + estimate_ops(tuple(ops))
    for j in joins:
        n += estimate_ops(j.body)
    if continuing:
        n += COST_CONTINUE
    return n


# Re-exported so `from split.plan import _terminates` keeps working -- notably
# `tests/test_terminates_agree.py`, which binds the Python rule to the Java
# one. The implementation lives in `lowering.ir`; this module had its own copy
# and a third appeared in `lower.py`, which is how three implementations of one
# rule came to exist with only two of them bound.
_terminates = terminates


def _rename(block: Block, shard: int) -> str:
    parsed = parse_qualified(block.name)
    return name_entity(block.identity, parsed.profile, shard).qualified


def _make_block(
    origin: Block, shard: int, ops: list[Op], joins: tuple[Join, ...]
) -> Block:
    return Block(
        identity=origin.identity,
        name=_rename(origin, shard),
        params=origin.params,
        body=tuple(ops),
        joins=joins,
    )


def max_case_depth(ops: tuple[Op, ...] | list[Op]) -> int:
    """Iterative CASE-nesting depth. RecursionError is not a refusal."""
    best = 0
    stack: list[tuple[tuple[Op, ...], int]] = [(tuple(ops), 0)]
    while stack:
        body, d = stack.pop()
        if d > best:
            best = d
        for op in body:
            if isinstance(op, OpCase):
                for _tag, inner in op.alts:
                    stack.append((inner, d + 1))
    return best


def _refuse_deep(ops: tuple[Op, ...] | list[Op], who: str) -> None:
    if max_case_depth(ops) > MAX_EXPR_DEPTH:
        raise Refusal(
            f"{who} nesting exceeds {MAX_EXPR_DEPTH} "
            "(F9 nested strict case)"
        )


def _check_case_tags(ops: tuple[Op, ...]) -> None:
    """Refuse inadmissible or collapsed-duplicate CASE tags, mirroring ``lower``.

    ``lower`` admits only ``__DEFAULT`` or an Int# literal and dedupes
    by Java-long value (``Long.parseLong`` collapses ``1#`` with
    ``01#`` and ``-0#`` with ``0#``), so a hand-built Block that skips
    lowering must meet the same rule here or the first alternative
    runs for both spellings. Iterative: RecursionError is not a
    refusal.
    """
    stack: list[tuple[Op, ...]] = [ops]
    while stack:
        body = stack.pop()
        for op in body:
            if isinstance(op, OpCase):
                seen: set[object] = set()
                for tag, alt_body in op.alts:
                    _check_case_tag(tag)
                    key: object = (
                        tag if tag == "__DEFAULT" else _int_hash_as_java_long(tag)
                    )
                    if key in seen:
                        raise Refusal(f"duplicate case tag value {tag}")
                    seen.add(key)
                    stack.append(alt_body)


def plan_block(block: Block) -> Plan:
    """Pure. The same Block yields the same Plan. No emission."""
    import sys

    _refuse_deep(block.body, "plan")
    for j in block.joins:
        _refuse_deep(j.body, "plan")
    old = sys.getrecursionlimit()
    sys.setrecursionlimit(max(old, MAX_EXPR_DEPTH * 10 + 500))
    try:
        return _plan_block_body(block)
    finally:
        sys.setrecursionlimit(old)


def _plan_block_body(block: Block) -> Plan:
    total = estimate_block(block)
    if total <= SPLIT_BLOCK_MAX:
        plan = Plan((Shard(0, block, None),))
        check_plan(plan)
        return plan

    body = list(block.body)
    groups: list[tuple[list[Op], tuple[Join, ...]]] = []
    i = 0
    while i < len(body):
        cur: list[Op] = []
        while i < len(body):
            trial = cur + [body[i]]
            trial_joins = _joins_needed(trial, block)
            more_after = i + 1 < len(body)
            cost = _group_cost(trial, trial_joins, continuing=more_after)
            if cur and cost > SPLIT_BLOCK_MAX:
                break
            if not cur and cost > SPLIT_BLOCK_MAX:
                raise Refusal(
                    f"op does not fit in SPLIT_BLOCK_MAX={SPLIT_BLOCK_MAX}"
                )
            cur = trial
            i += 1
        if not cur:
            raise Refusal("empty shard")
        # Fall-through CASE as the last op of a non-final shard: the
        # emitter binds ``after`` and returns when nothing follows in
        # THIS method (moreFollows=false), so the plan's continue is
        # dead bytecode. Peel every trailing fall-through CASE onto
        # the next shard. The loop only pops and len(cur)>1 forbids
        # emptying, so |cur| strictly decreases and it terminates.
        while (
            i < len(body)
            and len(cur) > 1
            and isinstance(cur[-1], OpCase)
            and not _terminates(cur)
        ):
            cur = cur[:-1]
            i -= 1
        groups.append((cur, _joins_needed(cur, block)))

    assigned = {j.label for _ops, js in groups for j in js}
    unused = tuple(j for j in block.joins if j.label not in assigned)
    if unused:
        last_ops, last_js = groups[-1]
        merged = last_js + unused
        more = False
        if _group_cost(last_ops, merged, continuing=more) <= SPLIT_BLOCK_MAX:
            groups[-1] = (last_ops, merged)
        # Else drop them. An unused join that does not fit used to
        # become a final shard with an empty body; control fell into
        # the join (direct invocation values=0). They are unreachable.

    shards: list[Shard] = []
    n = len(groups)
    for idx, (ops, joins) in enumerate(groups):
        b = _make_block(block, idx, ops, joins)
        cont = None
        if idx + 1 < n and not _terminates(ops):
            nxt = parse_qualified(_rename(block, idx + 1)).member_name
            cont = nxt
        shards.append(Shard(idx, b, cont))
    plan = Plan(tuple(shards))
    check_plan(plan)
    return plan


def _needs_ldc_int(v: int) -> bool:
    """True when a slot index cannot use iconst/bipush/sipush.

    sipush holds a signed short. Slot 32768 is the first non-negative
    index that becomes ``ldc CONSTANT_Integer``.
    """
    return v < -32768 or v > 32767


def _pool_items(
    ops: tuple[Op, ...], joins: tuple[Join, ...] = ()
) -> tuple[list[str], list[int]]:
    """Unique lits/tags and sipush-overflow slot indices. Iterative.

    RecursionError is not a refusal: ``jump_targets`` and
    ``max_case_depth`` already walk CASE nests this way. A recursive
    walk here turned ``test_deep_nesting_is_a_typed_refusal`` into a
    crash on the emit path, which charges the class-level pool before
    encode.
    """
    consts: list[str] = []
    ldc_ints: list[int] = []

    def add_const(text: str) -> None:
        if text not in consts:
            consts.append(text)

    def add_slot(v: int) -> None:
        if _needs_ldc_int(v) and v not in ldc_ints:
            ldc_ints.append(v)

    stack: list[tuple[Op, ...]] = [ops]
    for j in joins:
        for n in j.params:
            add_slot(n)
        stack.append(j.body)
    while stack:
        body = stack.pop()
        for op in body:
            if isinstance(op, OpLit):
                add_const(op.text)
                add_slot(op.dest)
            elif isinstance(op, OpApply):
                for n in op.args:
                    add_slot(n)
                for n in op.dests:
                    add_slot(n)
            elif isinstance(op, OpUnbox):
                add_slot(op.scrutinee)
                add_slot(op.dest)
            elif isinstance(op, OpJump):
                for n in op.args:
                    add_slot(n)
            elif isinstance(op, OpReturn):
                for n in op.slots:
                    add_slot(n)
            elif isinstance(op, OpCase):
                add_slot(op.scrutinee)
                for tag, inner in op.alts:
                    if tag != "__DEFAULT":
                        add_const(tag)
                    stack.append(inner)
    return consts, ldc_ints


def estimate_pool(plan: Plan) -> int:
    """Upper bound on the emitted constant-pool count.

    Counts every ldc / ldc2_w the emitter can emit from this plan:

    * unique OpLit texts and unique non-``__DEFAULT`` CASE tags
      (CONSTANT_Long or CONSTANT_Double, two slots each);
    * unique slot indices outside the sipush range (CONSTANT_Integer,
      one slot each). Join params are loadInt sources too (emitJump).

    Class/method/field refs for Bank, I, D, and shard continues sit in
    POOL_BASE / POOL_PER_SHARD. Over-counting a Long that is both a
    lit and a tag is conservative.
    """
    consts: list[str] = []
    ldc_ints: list[int] = []
    for s in plan.shards:
        c, i = _pool_items(s.block.body, s.block.joins)
        for text in c:
            if text not in consts:
                consts.append(text)
        for v in i:
            if v not in ldc_ints:
                ldc_ints.append(v)
    return (
        POOL_BASE
        + POOL_PER_SHARD * len(plan.shards)
        + POOL_PER_LIT * len(consts)
        + POOL_PER_LDC_INT * len(ldc_ints)
    )


def estimate_class_pool(blocks: tuple[Block, ...] | list[Block]) -> int:
    """Class-level pool bound. Unique constants across every method.

    Per-identity ``estimate_pool`` cannot see two bindings that share a
    class (R09). POOL_BASE is charged once; constants are unioned.
    """
    consts: list[str] = []
    ldc_ints: list[int] = []
    for b in blocks:
        c, i = _pool_items(b.body, b.joins)
        for text in c:
            if text not in consts:
                consts.append(text)
        for v in i:
            if v not in ldc_ints:
                ldc_ints.append(v)
    return (
        POOL_BASE
        + POOL_PER_SHARD * len(blocks)
        + POOL_PER_LIT * len(consts)
        + POOL_PER_LDC_INT * len(ldc_ints)
    )


def check_plan(plan: Plan, *, budgets: bool = True) -> None:
    """Refuse a plan that would overflow a budget or move a join across shards.

    Every shard body and join body also meets ``lower``'s CASE-tag rule
    (no collapsed duplicates) and every shard refuses duplicate join
    labels, so hand-built IR cannot slip past what lowering refuses.

    ``budgets=False`` is the emit path: unsplit diagnostic emits (the
    splitter's negative controls) must still run join-body and
    final-shard rules without the SPLIT_BLOCK_MAX knife.
    """
    if not plan.shards:
        raise Refusal("empty plan")
    for i, s in enumerate(plan.shards):
        if s.index != i:
            extra = ""
            if len(plan.shards) == 1 and i == 0 and s.index != 0:
                extra = (
                    f"; unsplit emit of $s{s.index} expects shard 0"
                )
            raise Refusal(
                f"shard indices are not dense: {s.index} at {i}{extra}"
            )
        if budgets:
            cont_cost = COST_CONTINUE if s.continue_to else 0
            est = estimate_block(s.block) + cont_cost
            if est > SPLIT_BLOCK_MAX:
                raise Refusal(
                    f"shard {s.index} estimate {est} exceeds "
                    f"SPLIT_BLOCK_MAX={SPLIT_BLOCK_MAX}"
                )
            if est > METHOD_CODE_MAX:
                raise Refusal(
                    f"shard {s.index} estimate {est} exceeds "
                    f"METHOD_CODE_MAX={METHOD_CODE_MAX}"
                )
        seen_joins: set[str] = set()
        for j in s.block.joins:
            if j.label in seen_joins:
                raise Refusal(f"duplicate join binder {j.label}")
            seen_joins.add(j.label)
        have = {j.label for j in s.block.joins}
        _check_case_tags(s.block.body)
        for j in s.block.joins:
            _check_case_tags(j.body)
        for lab in jump_targets(s.block.body):
            if lab not in have:
                raise Refusal(f"join {lab} crosses shard {s.index}")
        for j in s.block.joins:
            for lab in jump_targets(j.body):
                if lab not in have:
                    raise Refusal(f"join {lab} crosses shard {s.index}")
        parsed = parse_qualified(s.block.name)
        if parsed.shard != s.index:
            raise Refusal(
                f"shard {s.index} named $s{parsed.shard}"
            )
        if parsed.identity != s.block.identity:
            raise Refusal("shard identity drifted")
        if i + 1 < len(plan.shards) and s.continue_to is None:
            if not _terminates(s.block.body):
                raise Refusal(
                    f"shard {s.index} is not final and has no continue"
                )
        if (
            i + 1 < len(plan.shards)
            and s.block.body
            and isinstance(s.block.body[-1], OpCase)
            and not _terminates(s.block.body)
        ):
            raise Refusal(
                f"shard {s.index} ends on a fall-through CASE"
            )
        # Final shard: without joins the library verifier catches a
        # fall-through body. With joins it is silent and control runs
        # into the first join. Reverting this rule reddens
        # test_final_shard_body_must_terminate_when_joins_are_present.
        if i + 1 == len(plan.shards) and s.block.joins:
            if not _terminates(s.block.body):
                raise Refusal(
                    f"shard {s.index} is final but its body falls through "
                    "into a join"
                )
    _check_continue_chain(plan)
    if budgets:
        pool = estimate_pool(plan)
        if pool > POOL_MAX:
            raise Refusal(f"pool estimate {pool} exceeds POOL_MAX={POOL_MAX}")
    # A join body that falls through drops the rest of the method. The
    # emitter binds no label after it, so control runs into whatever join
    # was emitted next and the answer is silently empty. Same defect as a
    # shard ending on a fall-through CASE; that rule asks about method
    # bodies, and nothing asked about join bodies. lower() cannot produce
    # one, so this is hand-built IR only -- graded and refused like its
    # twins rather than left to the emitter.
    for shard in plan.shards:
        for join in shard.block.joins:
            if not _terminates(join.body):
                raise Refusal(
                    f"join {join.label!r} in shard {shard.index} has a body "
                    "that falls through; a join body must return or jump"
                )



def _check_continue_chain(plan: Plan) -> None:
    """The continue graph is a simple path. Presence is not the target.

    Every continue names a shard that exists. No self-continue, no
    cycle. A live continue is always i → i+1 (plan_block only ever
    produces that). Skipping a live shard is refused.
    """
    members = {
        parse_qualified(s.block.name).member_name: s.index for s in plan.shards
    }
    succ: dict[int, int] = {}
    for s in plan.shards:
        if s.continue_to is None:
            continue
        if s.continue_to not in members:
            raise Refusal(
                f"shard {s.index} continues to {s.continue_to} "
                "which is not a shard"
            )
        dest = members[s.continue_to]
        if dest == s.index:
            raise Refusal(f"shard {s.index} continues to itself")
        succ[s.index] = dest
    for start in succ:
        seen: list[int] = []
        cur = start
        while cur in succ:
            if cur in seen:
                path = seen + [cur]
                raise Refusal(
                    "continue cycle " + "->".join(str(i) for i in path)
                )
            seen.append(cur)
            cur = succ[cur]
    for src, dest in succ.items():
        if dest != src + 1:
            raise Refusal(
                f"shard {src} continues to shard {dest}, "
                f"not shard {src + 1}"
            )


def plan_text(plan: Plan) -> str:
    """Deterministic encoding of a plan. Compared across N clean runs."""
    lines = ["GHC-JVM-PLAN-v0", f"shards {len(plan.shards)}"]
    for s in plan.shards:
        cont = s.continue_to if s.continue_to else "none"
        lines.append(
            f"shard {s.index} {s.block.name} continue {cont} "
            f"ops {len(s.block.body)} joins {len(s.block.joins)}"
        )
        for op in s.block.body:
            if isinstance(op, OpJump):
                lines.append(f"  jump {op.label}")
        for j in s.block.joins:
            lines.append(f"  join {j.label}")
    return "\n".join(lines) + "\n"
