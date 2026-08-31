<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review request — 190000Z write-locus pin

## Scope

Read-only adversarial review of
`oracle/0001/evidence/2026-08-31T190000Z-0020-rev49-c3-iface-hash-write-locus-pin/`.

## Claims

1. optp path is stabilize → GHC write → whole-file copy_back; no post-write `.hi` mutation.
2. Hypothesis matrix: recompute-after-rewrite falsified as optp step; whole-file baseline clone falsified; stabilize-before-hash not the locus of the 180000Z split; stale-hash graft open but not optp.
3. `causal_lever_proven` remains false; no fix/Rule-14.

## Ask

ACCEPT / ACCEPT-WITH-ERRATA / REJECT. Confirm lever/fix bits stay false unless you explicitly prove a pin that authorizes a minimal fix surface.

## Review status

**ACCEPT-WITH-ERRATA** in `review.json`. Call-order FACT; four hypothesis
verdicts accepted with F1–F2 errata on sticky/UsageFile implication strength.
`causal_lever_proven=false`; all permission bits false. No Rule-14.

