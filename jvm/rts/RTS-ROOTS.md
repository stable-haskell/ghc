<!-- SPDX-License-Identifier: Apache-2.0 -->
# RTS root file

`rts-roots.json` (schema: `schemas/rts-roots.schema.json`) is the versioned
RTS root set for Goal 0026 (XU-D4, XU2-7 rule): every root names the RTS
code that consumes it, and a root without a consumer is a gate failure
(`tests/primops/test_rts_roots.py`).

## Tuple tie

The file carries `profile_id` and `rts_abi`, which MUST equal the
`rts_abi` / INV-COMP-003 tuple in `profiles/initial-profile.json`. The
gate re-checks that tie plus the rooted message against the profile's
`target_defined` entry, so the root file cannot drift from the ABI it
claims.

## Scope: root file + roots gate (re-scoped, ER-2)

This slice roots the `tagToEnum#` out-of-range payload (ADR 0017 D6): an
interim `ErrorCall <message>` closure graph (a TC-R2 shape step, NOT the
native `SomeException`-wrapped throw) plus the `:` / `[]` / `C#`
constructors its `String` field is built from, all consumed by
`ghcjvm.rts.RtsExceptions.tagToEnumOutOfRange`. Constructor rows match
the JSTG `constructors` table the pinned frontend exports for
`ghc-internal` `ErrorCall`/`List`/`Char`, so compiled `case` code (which
discriminates on `info.tag` and reads fields per the JSTG descriptor)
reads the RTS-built graph's fields exactly as a compiler-built one.

CP-2 retirement is pending X-statics/X-cycle and linked ghc-internal
(the real `SomeException` closure is not linkable yet). TC-R2 and Goal
0026 AC4 stay open.

The remaining RTS-raised placeholders (`stackOverflow`,
`blockedIndefinitelyOnSTM`, `blockedIndefinitelyOnMVar`,
`nonTermination`) stay placeholders until their own slices retire them;
they are not roots in this file. `flushStdHandles` is H3 scope, not this
slice.
