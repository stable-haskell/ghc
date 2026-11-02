#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lower a validated JSTG binding to one JVM IR block.

Slots, never ``Arity=``. Join binders stay inside the block. A form
outside R4.1 is a refusal. The IR cannot express ``<clinit>``.

Names come from ``backend/naming``; this module does not reimplement
them.

Uncovered (GOAL-0004-FREEZE.md §2)
----------------------------------

Every sibling production module carries this section; this one did not,
and it is the module that took invalidating revision 1 (strict
sequencing, ``Case.bound``), repairs 7 and 8, and the M7 literal fix.

Declaring a gap **records scope**. It does not reduce a defect's
severity, satisfy an acceptance criterion, or make an unfixed problem
acceptable -- a declared HIGH is still a HIGH. What it does is let a
later reader tell a known limit from an unnoticed one, and make the
limit re-derivable without this session's context.

* **CASE alt tags are classified separately from literal atoms, and the
  two admissible sets genuinely differ.** An atom may be ``Int#``,
  ``Double#`` (``2.0##``, ``1e5##``) or the other admitted forms; an alt
  tag may only be ``__DEFAULT`` or an ``Int#`` value representable as a
  Java long, because ``Emit.emitCase`` resolves every non-default tag
  through ``Long.parseLong``. Reusing the atom set here would admit
  ``Double#`` tags and reach ``parseLong`` anyway. The asymmetry is
  deliberate and is not the twin-classifier defect.
* **Body-vs-bundle fidelity is not checked.** No STG body is read from
  the bundle -- it carries digests -- so every ``Binding`` body reaching
  this module is transcribed by hand. Declared also at ``admit.py``.
* **Hand-built IR is the input type.** ``lower()`` cannot produce a
  fall-through join body, a non-terminating alt, or a shard-bearing
  block; ``check_plan`` refuses those shapes because ``Block`` is the
  declared input to the components downstream, not because this module
  emits them.
* **Recursion depth** is bounded by ``MAX_EXPR_DEPTH`` and refused as a
  typed ``Refusal``; the shared recursion guard raises the interpreter
  limit and restores the entry baseline when the last active caller exits.
* **Semantic correctness beyond the admitted forms** is not claimed.
  R4.1's seven forms are what the corpus exercises; twelve of the
  bundle's fifteen exports are refused by name rather than compiled.
"""
from __future__ import annotations

import re

from naming.names import Refusal as NameRefusal
from naming.names import name_entity

from .ir import (
    terminates,
    ADMITTED_FORMS,
    ALLOW_FOREIGN,
    DENIED_FORMS,
    FORM_ARITY,
    FORM_WIDTH,
    App,
    Binding,
    Block,
    Case,
    Expr,
    Join,
    JoinBinder,
    Jump,
    Lit,
    Op,
    OpApply,
    OpCase,
    OpJump,
    OpLit,
    OpReturn,
    OpUnbox,
    Refusal,
    Ret,
    SlotRef,
    Unbox,
)

# GHC atoms: 7# Int#, 2.0## Double#, 1.5# Float#, 5## Word#.
# R4.1 admits Int# and Double# widths. Float# and Word# are refused
# by name, not silently stored as the other width (F8).
_LIT_INT = re.compile(r"^-?\d+#$", re.ASCII)
_LIT_WORD = re.compile(r"^-?\d+##$", re.ASCII)
_LIT_FRAC = re.compile(r"^-?\d+\.\d+(?:[eE][+-]?\d+)?$", re.ASCII)
_LIT_EXP = re.compile(r"^-?\d+[eE][+-]?\d+$", re.ASCII)

#: F9. Nested strict ``case`` is the shape of a large STG function.
#: A typed refusal at this depth; a RecursionError is not.
MAX_EXPR_DEPTH = 4096

_FOREIGN_PREFIXES: tuple[str, ...] = ("__ffi", "__primcall", "ccall")


def _is_foreign(form: str) -> bool:
    if form in ALLOW_FOREIGN:
        return False
    lowered = form.lower()
    if "foreign" in lowered:
        return True
    return any(form.startswith(p) for p in _FOREIGN_PREFIXES)


def _refuse_form(form: str) -> None:
    if form == "<clinit>" or form.lower() == "clinit":
        raise Refusal("IR cannot express <clinit>")
    if form in DENIED_FORMS:
        raise Refusal(
            f"denied form {form} is never lowered "
            "(R5.1 info-table-pointer-and-raw-closure-payload)"
        )
    if _is_foreign(form):
        raise Refusal(
            f"foreign form {form} is refused; ALLOW_FOREIGN is empty"
        )
    if form not in ADMITTED_FORMS:
        raise Refusal(f"unclassified-stg-form: {form}")


class _Slots:
    """Dense bank. Indices are allocated in a fixed order, never by set walk."""

    def __init__(self, params: tuple[str, ...]) -> None:
        if len(params) != len(tuple(dict.fromkeys(params))):
            raise Refusal("slot names are not unique")
        self._env: dict[str, int] = {name: i for i, name in enumerate(params)}
        self._next: int = len(params)

    def lookup(self, name: str) -> int:
        if name not in self._env:
            raise Refusal(f"unknown slot {name}")
        return self._env[name]

    def bind(self, name: str) -> int:
        # GHC STG names are unique. A case binder colliding with an
        # alt's Unbox binder is not real input; refuse it as a named
        # collision, not a silent shadow and not a bare "already bound".
        if name in self._env:
            raise Refusal(
                f"slot name collision: in-scope binder {name!r} "
                f"and unbox binder {name!r}"
            )
        i = self._next
        self._next += 1
        self._env[name] = i
        return i

    def shadow(self, name: str) -> int:
        """Join-param binder: same source name, a fresh bank index."""
        i = self._next
        self._next += 1
        self._env[name] = i
        return i

    def snapshot(self) -> dict[str, int]:
        return dict(self._env)

    def restore(self, env: dict[str, int]) -> None:
        self._env = env

    def alloc(self) -> int:
        i = self._next
        self._next += 1
        return i

    def alias(self, name: str, idx: int) -> int:
        """Bind a name to an existing slot (strict-seq ``of`` binder)."""
        self._env[name] = idx
        return idx


def _lit_kind(text: str) -> str:
    """Classify a GHC unboxed literal. Empty string: not a literal."""
    if text.endswith("##"):
        inner = text[:-2]
        if _LIT_WORD.fullmatch(text):
            return "Word#"
        if _LIT_FRAC.fullmatch(inner) or _LIT_EXP.fullmatch(inner):
            return "Double#"
        return ""
    if text.endswith("#"):
        if _LIT_INT.fullmatch(text):
            return "Int#"
        inner = text[:-1]
        if _LIT_FRAC.fullmatch(inner) or _LIT_EXP.fullmatch(inner):
            return "Float#"
        return ""
    return ""


def _emit_double_inner(inner: str) -> str:
    """One Double# classifier for lower and the DENY emitter.

    Emit.java (DENY) picks parseDouble vs parseLong by ``indexOf('.')``.
    GHC writes ``1e5##`` with no decimal point. Insert ``.0`` before the
    exponent so the stored form is a double on that side too.
    """
    if "." in inner:
        return inner
    m = re.match(r"^([+-]?\d+)([eE][+-]?\d+)$", inner)
    if m:
        return m.group(1) + ".0" + m.group(2)
    return inner + ".0"


def _emit_lit_text(text: str, kind: str) -> str:
    """Emit.java strips one trailing # and treats a '.' as double.

    Double# source spelling is ``2.0##``. Store ``2.0#`` so the
    (DENY) emitter does not parseDouble(\"2.0#\") after one strip.
    """
    if kind == "Double#":
        inner = text[:-2] if text.endswith("##") else text[:-1]
        return _emit_double_inner(inner) + "#"
    return text


def _admitted_lit_kind(text: str) -> str:
    """Atom admission: ``Int#`` or ``Double#``. CASE tags do not use this.

    R4.1 admits both widths as atoms. emitCase always ``parseLong``s a
    non-``__DEFAULT`` tag, so the tag predicate is Int#-only and lives
    in ``_check_case_tag``.
    """
    kind = _lit_kind(text)
    if kind in ("Float#", "Word#"):
        raise Refusal(
            f"literal {text!r} is a {kind} atom; R4.1 does not "
            f"admit {kind} (admitted unboxed literals are Int# and Double#)"
        )
    if kind not in ("Int#", "Double#"):
        raise Refusal(f"not an unboxed literal: {text!r}")
    return kind


# java.lang.Long; emitCase parseLongs the tag after stripping one '#'.
_JAVA_LONG_MIN = -9223372036854775808
_JAVA_LONG_MAX = 9223372036854775807
# Digit count of 2**63-1 / 2**63. Longer decimals cannot be a Java long.
# Checked BEFORE int(): Python raises ValueError past 4300 digits.
_JAVA_LONG_MAX_DIGITS = 19


def _int_hash_as_java_long(tag: str) -> int:
    """Parse an Int# tag as a Java long, or refuse by name.

    Leading zeros are a legal spelling of a representable value: strip
    them, then count significant digits. Twenty zeros is 0; a padded
    Long.MAX_VALUE still fits. 5000 nines still exceed the 19-digit
    limit and never reach ``int()``. Do not call
    ``sys.set_int_max_str_digits``.
    """
    inner = tag[:-1]
    negative = inner.startswith("-")
    digits = inner[1:] if negative else inner
    significant = digits.lstrip("0")
    if not significant:
        return 0
    n_digits = len(significant)
    if n_digits > _JAVA_LONG_MAX_DIGITS:
        raise Refusal(
            f"case tag length {n_digits} exceeds limit {_JAVA_LONG_MAX_DIGITS}"
        )
    n = int(significant)
    if negative:
        n = -n
    if n < _JAVA_LONG_MIN or n > _JAVA_LONG_MAX:
        raise Refusal(
            f"case tag {tag!r} is an Int# literal outside the signed "
            f"64-bit range Long.parseLong can represent"
        )
    return n


def _check_case_tag(tag: str) -> None:
    """Admit ``__DEFAULT`` or an Int# literal representable as a Java long.

    Distinct from ``_admitted_lit_kind``. Atoms admit Double# (2.0##,
    1e5## lower and emit). emitCase calls Long.parseLong on every
    non-default tag, so a Double# tag that reused the atom set would
    still die. Float# and Word# stay refused by name; this is not tag
    support for those widths.
    """
    if tag == "__DEFAULT":
        return
    kind = _lit_kind(tag)
    if kind in ("Float#", "Word#"):
        raise Refusal(
            f"literal {tag!r} is a {kind} atom; R4.1 does not "
            f"admit {kind} (admitted unboxed literals are Int# and Double#)"
        )
    if kind == "Double#":
        raise Refusal(
            f"case tag {tag!r} is a Double# literal; CASE alt tags "
            f"are Int# or __DEFAULT (Double# is admitted only as an atom)"
        )
    if kind != "Int#":
        raise Refusal(f"not an unboxed literal: {tag!r}")
    _int_hash_as_java_long(tag)


def _atom(atom: SlotRef | Lit, bank: _Slots, ops: list[Op]) -> int:
    if isinstance(atom, SlotRef):
        return bank.lookup(atom.name)
    if isinstance(atom, Lit):
        kind = _admitted_lit_kind(atom.text)
        dest = bank.alloc()
        ops.append(OpLit(_emit_lit_text(atom.text, kind), dest))
        return dest
    raise Refusal(f"not an atom: {type(atom).__name__}")


def _scrutinee_expr(scrut: Expr | str) -> Expr:
    if isinstance(scrut, str):
        return SlotRef(scrut)
    return scrut


def _is_strict_seq(expr: Case) -> bool:
    return len(expr.alts) == 1 and expr.alts[0][0] == "__DEFAULT"


def _value_slot(dests: tuple[int, ...]) -> int:
    """Result slot of an expression used as a value.

    A branching case yields dests=() and cannot be a value. That is a
    typed refusal, not IndexError on dests[0].
    """
    if not dests:
        raise Refusal(
            "a branching case cannot be used as a value; "
            "it produces no result slot"
        )
    return dests[0]


def _lower_expr(
    expr: Expr, bank: _Slots, depth: int = 0
) -> tuple[tuple[Op, ...], tuple[int, ...]]:
    if depth > MAX_EXPR_DEPTH:
        raise Refusal(
            f"expression nesting exceeds {MAX_EXPR_DEPTH} "
            "(F9 nested strict case)"
        )
    if isinstance(expr, (SlotRef, Lit)):
        ops: list[Op] = []
        slot = _atom(expr, bank, ops)
        return tuple(ops), (slot,)

    if isinstance(expr, App):
        _refuse_form(expr.form)
        want = FORM_ARITY[expr.form]
        if len(expr.args) != want:
            raise Refusal(
                f"{expr.form} takes {want} args, got {len(expr.args)}"
            )
        ops = []
        args = tuple(_atom(a, bank, ops) for a in expr.args)
        width = FORM_WIDTH[expr.form]
        dests = tuple(bank.alloc() for _ in range(width))
        ops.append(OpApply(expr.form, args, dests))
        return tuple(ops), dests

    if isinstance(expr, Unbox):
        if expr.form not in ("I#", "D#"):
            raise Refusal(f"unbox form {expr.form} is not I# or D#")
        ops = []
        src = bank.lookup(expr.scrutinee)
        dest = bank.bind(expr.bound)
        ops.append(OpUnbox(expr.form, src, dest))
        body_ops, dests = _lower_expr(expr.body, bank, depth + 1)
        return tuple(ops) + body_ops, dests

    if isinstance(expr, Case):
        return _lower_case(expr, bank, depth)

    if isinstance(expr, Jump):
        ops = []
        args = tuple(_atom(a, bank, ops) for a in expr.args)
        ops.append(OpJump(expr.label, args))
        return tuple(ops), ()

    if isinstance(expr, Ret):
        ops = []
        slots = tuple(_atom(a, bank, ops) for a in expr.slots)
        ops.append(OpReturn(slots))
        return tuple(ops), slots

    raise Refusal(
        f"no lowering for {type(expr).__name__}; a form outside the "
        "table is a refusal, not a gap"
    )


def _lower_case(
    expr: Case, bank: _Slots, depth: int
) -> tuple[tuple[Op, ...], tuple[int, ...]]:
    if not expr.alts:
        raise Refusal("case has no alternatives")
    scrut = _scrutinee_expr(expr.scrutinee)

    if _is_strict_seq(expr):
        # §4a: case <expr> of binder { __DEFAULT -> e } is sequencing.
        saved = bank.snapshot()
        scrut_ops, dests = _lower_expr(scrut, bank, depth + 1)
        # ORDER MATTERS. `_value_slot` runs first so that a branching case
        # used as a value keeps its existing diagnostic ("branching"/"value"),
        # which `test_branching_case_as_a_value_is_a_typed_refusal` asserts.
        # An earlier draft checked termination first and preempted it.
        # A GENUINE terminator (OpReturn/OpJump) is named as one, before
        # `_value_slot` can call it "a branching case used as a value" -- the
        # wrong name for a shape that is not a branching case. A branching
        # case still reaches `_value_slot` and keeps its own diagnostic,
        # pinned by test_branching_case_as_a_value_is_a_typed_refusal.
        if scrut_ops and isinstance(scrut_ops[-1], (OpReturn, OpJump)):
            raise Refusal(
                "a terminating expression cannot be sequenced; "
                "its continuation is unreachable"
            )
        if expr.bound is not None:
            bank.alias(expr.bound, _value_slot(dests))
        if terminates(scrut_ops):
            raise Refusal(
                "a terminating expression cannot be sequenced; "
                "its continuation is unreachable"
            )
        body_ops, body_dests = _lower_expr(expr.alts[0][1], bank, depth + 1)
        bank.restore(saved)
        return scrut_ops + body_ops, body_dests

    # Branching case. Evaluate a non-slot scrutinee into a slot first.
    prefix: tuple[Op, ...] = ()
    if isinstance(scrut, SlotRef):
        src = bank.lookup(scrut.name)
    else:
        prefix_ops, dests = _lower_expr(scrut, bank, depth + 1)
        prefix = prefix_ops
        if prefix_ops and isinstance(prefix_ops[-1], (OpReturn, OpJump)):
            raise Refusal(
                "a terminating expression cannot be a case scrutinee; "
                "the dispatch is unreachable"
            )
        src = _value_slot(dests)
        if terminates(prefix_ops):
            raise Refusal(
                "a terminating expression cannot be a case scrutinee; "
                "the dispatch is unreachable"
            )

    seen: list[object] = []
    alts: list[tuple[str, tuple[Op, ...]]] = []
    for tag, body in expr.alts:
        _check_case_tag(tag)
        # Dedupe by VALUE, not by text. `_int_hash_as_java_long` deliberately
        # admits leading zeros and `-0#`, and `Emit.emitCase` dispatches every
        # non-default tag through `Long.parseLong`, so "7#" and "07#" name ONE
        # dispatch target and the second alt body would be unreachable.
        key: object = (tag if tag == "__DEFAULT"
                       else _int_hash_as_java_long(tag))
        if key in seen:
            raise Refusal(f"duplicate case tag value {tag}")
        seen.append(key)
        # M1: sibling alts may bind the same name. Snapshot like joins.
        saved = bank.snapshot()
        if expr.bound is not None:
            bank.alias(expr.bound, src)
        body_ops, dests = _lower_expr(body, bank, depth + 1)
        bank.restore(saved)
        # `terminates`, not a last-op isinstance test. Testing only for
        # OpReturn/OpJump appended a DEAD OpReturn after an alt body ending in
        # a terminating OpCase. `_lower_body` below already tested for OpCase
        # as well -- same file, same author -- so this was an oversight, and
        # `terminates` is the precise form both should have used.
        if not terminates(body_ops):
            body_ops = body_ops + (OpReturn(dests),)
        alts.append((tag, body_ops))
    return prefix + (OpCase(src, tuple(alts)),), ()


def _lower_join(join: JoinBinder, outer: _Slots) -> Join:
    # Join params occupy fresh slots in the same bank; they do not
    # become a second block. Names may repeat across joins (`k` on
    # both odd and even); shadow + restore keeps the outer env.
    # Two params of ONE join may not share a name: shadowing would
    # bind only the last slot and the earlier argument would be
    # unreachable (D-024).
    seen_params: set[str] = set()
    for s in join.slots:
        if s in seen_params:
            raise Refusal(f"duplicate join slot {s}")
        seen_params.add(s)
    saved = outer.snapshot()
    params = tuple(outer.shadow(s) for s in join.slots)
    body_ops, dests = _lower_expr(join.body, outer, 0)
    if not terminates(body_ops):        # same oversight as the alt site above
        body_ops = body_ops + (OpReturn(dests),)
    outer.restore(saved)
    return Join(label=join.name, params=params, body=body_ops)


def lower(binding: Binding, profile: str, shard: int = 0) -> Block:
    """Pure. ``source_arity`` is ignored; ``slots`` is the ABI."""
    from recursion_guard import raised_recursion

    with raised_recursion(MAX_EXPR_DEPTH * 10 + 500):
        return _lower_body(binding, profile, shard)


def _lower_body(binding: Binding, profile: str, shard: int) -> Block:
    try:
        named = name_entity(binding.identity, profile, shard)
    except NameRefusal as exc:
        raise Refusal(str(exc)) from exc
    if "<clinit>" in named.qualified or named.member_name == "<clinit>":
        raise Refusal("IR cannot express <clinit>")

    # THE TRAP. Never ``range(binding.source_arity)``.
    bank = _Slots(binding.slots)
    params = tuple(range(len(binding.slots)))

    body_ops, dests = _lower_expr(binding.body, bank, 0)
    # This site already included OpCase and so was already right; `terminates`
    # is strictly more precise, since a NON-terminating OpCase does fall
    # through and does need a return.
    if not terminates(body_ops):
        body_ops = body_ops + (OpReturn(dests),)

    labels: list[str] = []
    joins: list[Join] = []
    for j in binding.joins:
        if j.name in labels:
            raise Refusal(f"duplicate join binder {j.name}")
        labels.append(j.name)
        joins.append(_lower_join(j, bank))

    block = Block(
        identity=binding.identity,
        name=named.qualified,
        params=params,
        body=body_ops,
        joins=tuple(joins),
    )
    _check_no_clinit(block)
    _check_joins_local(block, labels)
    return block


def _walk_ops(ops: tuple[Op, ...]) -> tuple[Op, ...]:
    out: list[Op] = []
    for op in ops:
        out.append(op)
        if isinstance(op, OpCase):
            for _tag, body in op.alts:
                out.extend(_walk_ops(body))
    return tuple(out)


def _check_no_clinit(block: Block) -> None:
    if "<clinit>" in block.name:
        raise Refusal("IR cannot express <clinit>")
    if "clinit" in Block.__dataclass_fields__:
        raise Refusal("IR grew a clinit field")
    for op in _walk_ops(block.body):
        if isinstance(op, OpApply) and (
            op.form == "<clinit>" or op.form.lower() == "clinit"
        ):
            raise Refusal("IR cannot express <clinit>")
    for join in block.joins:
        for op in _walk_ops(join.body):
            if isinstance(op, OpApply) and (
                op.form == "<clinit>" or op.form.lower() == "clinit"
            ):
                raise Refusal("IR cannot express <clinit>")


def _check_joins_local(block: Block, labels: list[str]) -> None:
    known = tuple(labels)
    for op in _walk_ops(block.body):
        if isinstance(op, OpJump) and op.label not in known:
            raise Refusal(
                f"join {op.label} is not a binder of this block"
            )
    for join in block.joins:
        for op in _walk_ops(join.body):
            if isinstance(op, OpJump) and op.label not in known:
                raise Refusal(
                    f"join {op.label} is not a binder of this block"
                )


def check_slots_not_arity(binding: Binding, block: Block) -> None:
    """Fail if the block trusted ``Arity=`` instead of unarised slots."""
    nslots = len(binding.slots)
    if len(block.params) != nslots:
        extra = ""
        if (
            binding.source_arity is not None
            and len(block.params) == binding.source_arity
        ):
            extra = f" (tracked Arity={binding.source_arity})"
        raise Refusal(
            f"block has {len(block.params)} params; unarised width is "
            f"{nslots}{extra}"
        )
