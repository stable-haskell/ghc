<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0024 ThreadId/fork oracle record

`ROOT-THREADID-CONTRACT-REVIEW.md` is the binding ThreadId/fork contract
review, preserved verbatim (9813B, sha256
`229ec7e4559725c32adf14ff4cc4173ba741a4802dbc883d5f09c07f0348e3c7`).

Status: the review's six compiled-Haskell discriminators are PROPOSALS,
all UNRUN. Their predictions are source-derived, not captured oracle
results. Source, flags, outputs, and config get retained at run time
(fork integration); captured native results land under
`oracle/expected/` per `oracle/README.md` (coordinator-owned;
implementation slices may not edit them).

Do not run, retune, or weaken the discriminators outside the recorded
fork-integration decision (M1). See ADR 0023 Corrections 2026-10-14 and
the Goal 0024 evidence log.

`ROOT-THREADID-CORRECTION-DELTA-REVIEW.md` is the binding D1/D2/D3
correction-delta review, preserved verbatim (11374B, sha256
`01af8d63ba1c8a0106b90e08cd29bc6af381e2272e280bbc20e8f7ba4837f8aa`).
Its three targeted regressions are LANDED in `ThreadIdSeamCheck`
(E8/D1, E9/D2, E10/D3) with failing-first probe evidence in the Goal
0024 evidence log; re-review scope is the repaired delta only.
