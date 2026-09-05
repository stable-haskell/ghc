# ADR 0009 — JSTG v1 specifies what the corpus uses; everything else is a declared feature

- **Status:** accepted (2026-09-06)
- **Date:** 2026-09-06
- **Goal:** 0003 (decides a scope question AC1 and AC4 leave open)

## Context

Goal 0003 AC1 requires the normative spec to describe *"every v1 node,
representation, ID, edge, safe-point, feature, and error condition **used by
the corpus**"*. AC4 requires *"at least one minimal negative fixture ... for
every semantic validation rule"*.

The corpus inventory
(`oracle/0003/evidence/2026-09-06-corpus-inventory/`) measured what that
bounds. Across all seven committed post-unarise dumps: **eight applied forms**,
five of them primops; one unboxed-sum type; one unboxed-tuple application; one
cross-module reference; one let-no-escape; **zero** FFI tokens.

Six areas the architecture needs are absent from the corpus entirely:
safe-points/stacks/TSOs/blackholes/PAPs; width and `Addr` unarise casts; FFI
and `__primcall`; exceptions/STM/async/threads; unboxed shapes beyond the
2-sum and 2-tuple, including the 3-tuple `unpackClosure#` returns but nothing
constructs; and sized ints/words and `Float#`.

The two criteria conflict on those six. A spec broad enough to cover them has
rules the corpus cannot express, and a rule the corpus cannot express cannot
have a negative fixture drawn from it. `docs/testing/GOAL-0003-FREEZE.md`
forbids widening the corpus to make this easier.

## Decision

**JSTG v1 specifies what the corpus uses. Everything else is a DECLARED
FEATURE, absent from v1 and refused by a v1 reader.**

Concretely:

1. The normative spec covers the eight forms, the two unboxed shapes, the
   cross-module edge and the let-no-escape the corpus actually contains, and
   the one error condition it exercises (`unpackClosure#` as
   info-table-pointer-and-raw-closure-payload).
2. Every rule so specified gets a minimal negative fixture drawn from the
   corpus, satisfying AC4 without exception.
3. The six absent areas are NOT specified as v1 rules and are NOT silently
   permitted. Each becomes a named feature that a producer must declare in a
   `requires` header. A v1 reader refuses an unrecognised required feature —
   the mechanism already built and fail-closed by default, with
   `SUPPORTED_FEATURES` empty.
4. A later goal that needs one of them adds its feature name, its rules, and
   its fixtures together, in the goal that can actually exercise it.

## Why this and not the broad reading

The broad reading produces **rules no fixture can falsify**. This project has
spent a session establishing that a check which cannot fail is worth nothing:
three Goal 0001 spikes shipped gates with no `System.exit`; a bundle hashed a
template plus a name list; an AC7 arm passed on a 0-byte artifact; an AC8 arm
asserted the absence of output its own fixture declined to generate. Writing
normative rules for constructs no artifact contains would manufacture that
condition deliberately, at specification level, where it is hardest to detect
later.

The narrow reading has a real cost and it is stated rather than hidden: **v1
cannot describe a program Goal 0005 will compile.** That is acceptable because
the version and feature mechanism makes the gap explicit at the boundary — a
producer emitting an unspecified construct must declare a feature, and a v1
reader refuses it loudly — rather than leaving a reader to accept something it
does not understand.

The alternative failure mode is worse. A broad v1 would let a producer emit,
say, a safe-point node against a rule that no fixture ever exercised, and a
reader would accept it on the strength of prose.

## Consequences

  * AC1 is satisfiable and AC4 is satisfiable without either being waived.
  * `SUPPORTED_FEATURES` stays empty in v1. Every `requires` value is refused.
  * The six absent areas are recorded in the spec as *known unspecified*, with
    the feature name reserved, so a later goal extends rather than discovers.
  * `int2Addr#`/`addr2Int#` remain UNRESOLVED from Goal 0002 and fall under
    the width/Addr cast feature. v1 neither accepts nor specifies them, which
    is the honest position while the architectural question is open.
  * When the corpus freeze is lifted — a width-only module is already
    unblocked and deliberately not added — the forms it introduces become
    candidates for a v1 minor revision WITH fixtures, not a silent widening.
