<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0013 amendment proposal — PAP recursive-group release fence

**Status:** PROPOSAL (not accepted). Operator decision after a fresh adversarial
review. This document does **not** amend the accepted ADR 0013 text or
`docs/testing/GOAL-0006-FREEZE.md`.

**Related:** periodic-review finding I2-2 on `agent/grok/review-1334-infra2`
(`1f63b199` CG-1 lowering); INV-RTS-004.

## Problem

Accepted ADR 0013 §3 row for PAP payload and GOAL-0006-FREEZE §4 claim "none
after construction" / "final fields, safe publication". JLS 17.5 freezes what
is reachable through a final field **at constructor exit**. The CG-1 lowering
keeps `Pap` fields final but fills env **array elements** with
`aastore`/`lastore`/`bastore` *after* `Pap.unsafeSharingEnv` returns. Those
stores are outside the JLS 17.5 freeze set.

Today nothing observable breaks only because ADR 0013 §1 confinement plus the
`Thread.start`/`join` edge in `BoundThread.call` publish the group. A later
carrier that receives a PAP through a weaker edge could observe a null env
slot.

## Proposed amendment (wording for a future accepted ADR)

Add a row (or footnote to the PAP payload row) approximately:

| Location | Writer → reader | Forbidden reorder | Mechanism | Notes |
|---|---|---|---|---|
| PAP payload, recursive escaping group | element stores → group escape | reader sees null/stale slot after publish | `VarHandle.releaseFence()` via `Pap.seal()` after the last store of the group; ordinary PAPs still clone at construction | Does not restore JLS 17.5 freeze of elements; names the release edge codegen must emit |

Ordinary (non-sharing) PAPs remain: constructor clones arrays → final-field
safe publication unchanged.

## Implementation already on this branch (pending acceptance)

- `Pap.unsafeSharingEnv` (renamed from `sharingEnv`) shares caller arrays.
- `Pap.seal()` wraps `VarHandle.releaseFence()`.
- Codegen emits one `invokestatic Pap.seal` after the last env store of each
  `localFunValues` group.
- `tests/goal0000` asserts the bytecode contains `Pap.seal` after a store.

## Non-goals of this proposal

- Editing the accepted ADR 0013 body or the Goal 0006 freeze in place.
- Claiming exact ephemeron / finalizer behaviour.
- Changing confinement (ADR 0013 §1).
