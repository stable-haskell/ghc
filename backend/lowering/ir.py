#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""JVM IR for Goal 0004 step 3. No bytecode library.

The alphabet is JSTG v1's, closed. A form outside the table is a
refusal, not a lowering gap: there is no default that guesses.

Uncovered (GOAL-0004-FREEZE.md §2), stated when the instrument lands:

* Splitting / sharding (a later planning pass).
* Boxed-heap layout of I# / D# results. The IR names a dest slot;
  it does not pick an object shape.
* Dispatcher shape, beyond that join binders do not reach it.
* Algebraic data constructors, thunks, PAPs, and ``Num.+`` — those
  are not R4.1 forms; they are refusals, not lowering gaps.
"""
from __future__ import annotations

from dataclasses import dataclass

#: R4.1 applied forms that lower. unpackClosure# is denied, not listed.
ADMITTED_FORMS: frozenset[str] = frozenset({
    "+#",
    "+##",
    "I#",
    "D#",
    "(#,#)",
    "int2Double#",
    "word2Int#",
})

#: R5.1. Never lowered.
DENIED_FORMS: frozenset[str] = frozenset({"unpackClosure#"})

#: refuse.ALLOW_FOREIGN. Empty by design; any foreign head is refused.
ALLOW_FOREIGN: frozenset[str] = frozenset()

#: Argument counts. A wrong count is a refusal, not a fill-in.
FORM_ARITY: dict[str, int] = {
    "+#": 2,
    "+##": 2,
    "I#": 1,
    "D#": 1,
    "(#,#)": 2,
    "int2Double#": 1,
    "word2Int#": 1,
}

#: Result width in unarised slots. `(#,#)` is two; everything else is one.
FORM_WIDTH: dict[str, int] = {
    "+#": 1,
    "+##": 1,
    "I#": 1,
    "D#": 1,
    "(#,#)": 2,
    "int2Double#": 1,
    "word2Int#": 1,
}


class Refusal(ValueError):
    """A form or binding this lowerer declines. Not a crash."""


# --- source binding (validated JSTG, already admitted) ---


@dataclass(frozen=True)
class SlotRef:
    name: str


@dataclass(frozen=True)
class Lit:
    """Unboxed literal, e.g. ``0#``. Not a form."""

    text: str


Atom = SlotRef | Lit


@dataclass(frozen=True)
class App:
    form: str
    args: tuple[Atom, ...]


@dataclass(frozen=True)
class Unbox:
    """Case on an admitted box constructor (I# / D#) binding one slot."""

    form: str
    scrutinee: str
    bound: str
    body: "Expr"


@dataclass(frozen=True)
class Case:
    """Unboxed 2-sum dispatch (R4.2), or strict sequencing (§4a).

    ``scrutinee`` may be an expression, not only a slot name. ``bound``
    is the STG ``of`` binder: alternatives see that name as the
    scrutinee value, and it shadows an outer slot of the same name
    for the alts' scope only. Strict sequencing and branching both
    honour it. No new applied form is admitted.
    """

    scrutinee: "Expr | str"
    alts: tuple[tuple[str, "Expr"], ...]
    bound: str | None = None


@dataclass(frozen=True)
class Jump:
    """Jump to a join binder of THIS binding. Never a new block."""

    label: str
    args: tuple[Atom, ...]


@dataclass(frozen=True)
class Ret:
    slots: tuple[Atom, ...]


Expr = App | Unbox | Case | Jump | Ret | Lit | SlotRef


@dataclass(frozen=True)
class JoinBinder:
    name: str
    slots: tuple[str, ...]
    body: Expr


@dataclass(frozen=True)
class Binding:
    """One validated JSTG binding.

    ``slots`` are unarised parameters in unarise order. ``source_arity``
    is the dump's ``Arity=`` and MUST NOT affect lowering — C5Unar.swapTup
    is Arity=1 with two slots.
    """

    identity: str
    slots: tuple[str, ...]
    body: Expr
    joins: tuple[JoinBinder, ...] = ()
    source_arity: int | None = None


# --- JVM IR (one block per binding) ---


@dataclass(frozen=True)
class OpApply:
    form: str
    args: tuple[int, ...]
    dests: tuple[int, ...]


@dataclass(frozen=True)
class OpUnbox:
    form: str
    scrutinee: int
    dest: int


@dataclass(frozen=True)
class OpLit:
    text: str
    dest: int


@dataclass(frozen=True)
class OpJump:
    label: str
    args: tuple[int, ...]


@dataclass(frozen=True)
class OpReturn:
    """Return by slot-bank index, not by JVM return type."""

    slots: tuple[int, ...]


@dataclass(frozen=True)
class OpCase:
    scrutinee: int
    alts: tuple[tuple[str, tuple["Op", ...]], ...]


Op = OpApply | OpUnbox | OpLit | OpJump | OpReturn | OpCase


@dataclass(frozen=True)
class Join:
    """A join binder as a jump target *inside* the enclosing block."""

    label: str
    params: tuple[int, ...]
    body: tuple[Op, ...]


@dataclass(frozen=True)
class Block:
    """One binding, one block. No ``clinit``, no nested block list.

    The type cannot express initialization that evaluates Haskell: there
    is no field and no op for it. Join binders live in ``joins``, not as
    sibling blocks.
    """

    identity: str
    name: str
    params: tuple[int, ...]
    body: tuple[Op, ...]
    joins: tuple[Join, ...] = ()


def terminates(ops: "list[Op] | tuple[Op, ...]") -> bool:
    """True when control cannot fall through the last op.

    THE canonical Python implementation. Its only twin is the emitter's
    `terminates()` in `backend/emit/Emit.java`, and
    `tests/test_terminates_agree.py` binds the two differentially.

    It lives here, rather than in `split.plan` or `lowering.lower`, because
    both need it and a rule written twice in one language drifts. An earlier
    repair added a third copy in `lower.py`, which the differential test did
    not know about; consolidating here removed it.

    `OpCase` terminates only if EVERY alternative terminates. The op kind is
    not that property: a DEFAULT alt of APPLY followed by more block ops is a
    fall-through.
    """
    if not ops:
        return False
    last = ops[-1]
    if isinstance(last, (OpReturn, OpJump)):
        return True
    if isinstance(last, OpCase):
        if not last.alts:
            return False
        return all(terminates(body) for _tag, body in last.alts)
    return False
