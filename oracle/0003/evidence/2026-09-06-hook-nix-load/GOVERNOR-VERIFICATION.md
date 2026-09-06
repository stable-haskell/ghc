<!-- SPDX-License-Identifier: Apache-2.0 -->
# Governor's check: the contention was real and the null is correctly refused

Verified from the raw rows, not the prose:

    hook runs                      30, all rc=0
    wall                           0.641 - 3.377s, median 1.590s
    "preflight subprocess timeout" 0 occurrences
    contention rows                621  (619 path-info, 2 eval)
    eval completions               max 174.6s
    path-info completions          max 3.0s, median 0.54s

So the daemon really was busy — a 174.6-second impure eval overlapped the
52.7-second test window — and `path-info` still completed in at most 3.0s
throughout. That is the mechanism, and it explains the null rather than
explaining it away: the 30s `PreflightDeadline` never fired because the thing
the test waits on never queued behind the thing making the machine busy.

## Why this is UNRESOLVED and not "fine"

The delegate refuses to close it, correctly. A null on THIS contention shows
that this contention does not produce the timeout. The original event was one
failure inside a full `make ready`, whose mix includes `native-ghc-recipe`, the
whole phase0 module with three serial 60-120s evals in one process, other d9c
provenance modules and the spikes — not two usagefile evals and a path-info
flood.

Whatever held `path-info` for more than 30 seconds that day is still
unidentified. Three populations of 30 on this machine give 0/90, which bounds
the rate at roughly 3% and establishes nothing about zero.

## What is being done about it

The population the delegate names — 30 runs of this test DURING an actual
`make ready` — is dispatched. That is the condition in which the failure was
observed, and it is the only one of the four that has not been tried.
