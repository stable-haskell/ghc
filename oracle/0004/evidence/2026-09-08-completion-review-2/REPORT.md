<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 completion review 2 — NOT COMPLETE

**Reviewer:** Fable 5.1, per the routing rule. Read-only; mutations in
`git clone --no-hardlinks` copies; main checkout verified byte-identical.
Pinned at `8fdcc607`, re-verified against `3bf9266a`.

Written after the fact, at the fourth review's insistence: this round's
findings existed only in commit prose, and the ledger states it derives from
the tree rather than from commit messages. A finding cited by a record that
does not hold it is the same defect this goal keeps producing.

**Verdict: NOT COMPLETE.**

## HIGH-H — the file-credential denial was an enumeration with vacuous controls

Repair 10 denied four credential paths. Measured under the production
profile with a plant resolving `user.home`: the four fail, and every other
store present reads — `~/.docker/config.json`, `~/.gnupg`,
`~/.config/nix/nix.conf`, `~/.zsh_history`,
`~/Library/Keychains/login.keychain-db`.

Both controls were vacuous: deleting all four deny lines left `test_sandbox`
9/9 OK, and restoring `HOME` to the allowlist also left it 9/9. The in-suite
test denied its whole fake home as a subpath and set `HOME` itself, so it
observed neither.

The profile was aimed by the harness's `Path.home()` while the child resolved
`user.home` from passwd. With `HOME` overridden the profile denied
`<elsewhere>/.aws` while the child read the real `~/.aws/credentials`, and
`HOME=<elsewhere> python3 -m unittest backend.tests.test_sandbox` was still
9/9 OK.

Closed at `b61850ee` by denying the passwd home wholesale, and superseded at
`3fb38de7` by a measured read set.

## MEDIUM-J — the consolidation over-refused a legitimate class

`3bf9266a` applied a per-binding shard invariant to the whole member list, so
one plain binding plus one sharded binding of the same module — required by
the one-class-per-module layout — refused with `shard 1 named $s0`. At
`8fdcc607` the same input emitted and ran. 197 tests green; no instrument.

**Governor-introduced**, by the twin consolidation. Closed at `b61850ee`:
`check_plan` runs per identity, and `emit.py` still holds no copy of the
rules.

## Also found

MEDIUM-C residual (prefix growth uncaught: adding `NIX_` left the suite
green; the predicate missed 31 of 38 real credential names). LOW-E′ (a chain
could skip a live shard: `0→2` and `0→2→1` accepted, printing 4 where the
honest chain prints 2). LOW-K (untyped `RecursionError` in `plan_block` at
depth ≥400 and `emit_block` at ≥1000; `lower()` raised the interpreter limit
to 41460 and never restored it).

## Verified sound in this round

`methods_count` — `Emit.java` builds exactly one method per Model plus the
`SLOTS` field, and `members == sorted(inspect_sizes keys)` on a 3-shard plan.
`Case.bound` across all five attack vectors, including determinism:
`alias()` never calls `alloc()`, so the slot bank's `_next` is unperturbed —
20 in-process emits gave one digest. The manifest half of the case-fold fix:
`IDENTITY` is ASCII-only, so `casefold()` has no Unicode gap.
