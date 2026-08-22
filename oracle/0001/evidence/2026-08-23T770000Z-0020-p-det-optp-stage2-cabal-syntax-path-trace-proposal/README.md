<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-PATH-TRACE proposal (770000Z)

Diagnostic-only path-selection trace layered on 760000Z combined capture.
Targets the single proved host Cabal-syntax invocation (`ord=1`).

| Item | Value |
|------|-------|
| Base helper | `d55edb4a…` (740000Z combined) |
| Proposed helper | `8436b95e…` (+ path trace) |
| New env | `GHC_JVM_OPTP_CAPTURE_PATH_TRACE=1` (requires v1+v2) |
| Trace prefix | `OptPPathTrace v1` |
| Review | `780000Z` (adversarial; separate evidence dir) |

Not wired. See `proposal.md`, `capture-plan.md`.
