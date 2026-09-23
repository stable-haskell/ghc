<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.RO-RTS — threaded oracle flavour

**Authority:** `OPERATOR-DECISION-RTS-FLAVOUR-2026-09-23`  
**Work package:** W1.RO-rts-threaded  
**Base:** `88714cfa`

## Delivered

1. Harness field `rts` defaults to `"threaded"`; any other flavour is refused at
   `--validate` and at capture.
2. Capture / `--check-native` links every oracle binary with `-threaded`;
   transcripts record `rts` and optional `runtime_flags`.
3. `COMPATIBILITY-CONTRACT` gains an **out-of-profile (not tested)** row for
   non-threaded-only native behaviour.
4. Optional `runtime_flags = ["+RTS", "-N", "-RTS"]` (etc.) so BoundThread* /
   `registerDelay` can return under threaded via the tool without ad-hoc
   `OPTIONS_GHC` linking (which never affected the link step).
5. Identity re-capture under `-threaded` of corpora that already had expected
   outputs (see `IDENTITY-REPORT.md`). Diffs would be findings; expected files
   are never silently re-frozen. RT-2 (integration): the harness pass covered
   138 of 188 oracle/0005 expected files (P-case `.out` only); the 50 N-case
   `.status` files, master's exception N05\*, and oracle/0022 (20/20) were
   re-proved under `-threaded` with commands recorded in the identity logs.

## W1.RO plan supersession

Operator RO-1/RO-2 instructions to **permanently remove** BoundThreadTrue,
BoundThreadFlag, and RegisterDelay for flavour reasons are **superseded** once
this tip INTEGRATEs: those cases **may return** under `rts = "threaded"` with
the capture tool (declare `runtime_flags` only if the case needs them, e.g.
`+RTS -N`). Other RO HIGHs (MaskBlocksAsync, shape census, `-O1` tool
provenance, split commits) still apply. Family/RO `--capture` remains blocked
until this WP INTEGRATEs.
