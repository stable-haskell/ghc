<!-- SPDX-License-Identifier: Apache-2.0 -->
# RTS root file

`rts-roots.json` (schema: `schemas/rts-roots.schema.json`) is the versioned
RTS root set for Goal 0026 (XU-D4, XU2-7 rule): every root names the RTS
code that consumes it, and a root without a consumer is a gate failure
(`tests/primops/test_rts_roots.py`).

## Tuple tie

The file carries `profile_id` and `rts_abi`, which MUST equal the
`rts_abi` / INV-COMP-003 tuple in `profiles/initial-profile.json`. The
gate re-checks that tie plus the top-handler rendering against the
profile's `target_defined` class and message, so the root file cannot
drift from the ABI it claims.

## Scope: root file + roots gate (re-scoped, EF-1)

This slice roots the `tagToEnum#` out-of-range payload (ADR 0017 D6):
the disclosed CP-2 placeholder, a nullary `C0` closure whose info name
is `rts-placeholder:tagToEnumOutOfRange`, consumed by
`ghcjvm.rts.RtsExceptions.tagToEnumOutOfRange`. It is NOT a typed
`ErrorCall` graph and NOT the native `SomeException`-wrapped throw: only
the top-handler rendering carries the native class and message. No typed
catchability is claimed.

CP-2 retirement is pending X-statics/X-cycle and linked ghc-internal
(the real `SomeException` closure is not linkable yet). TC-R2 and Goal
0026 AC4 stay open.

The remaining RTS-raised placeholders (`stackOverflow`,
`blockedIndefinitelyOnSTM`, `blockedIndefinitelyOnMVar`,
`nonTermination`) stay placeholders until their own slices retire them;
they are not roots in this file. `flushStdHandles` is H3 scope, not this
slice.
