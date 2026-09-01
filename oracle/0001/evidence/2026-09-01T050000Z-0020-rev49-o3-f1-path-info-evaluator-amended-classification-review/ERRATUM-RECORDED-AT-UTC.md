<!-- SPDX-License-Identifier: Apache-2.0 -->
# Erratum — 050 timestamp source labels

## Correction

A prior draft mislabeled `2026-09-01T05:16:15Z` as
`coordinator_receipt_utc`. That label is **false**.

## FACT — three stamps, exact attribution

| Field | Value | Attribution |
| --- | --- | --- |
| `sibling_codex_supervisor_host_date_utc` | `2026-09-01T05:16:15Z` | sibling Codex supervisor host `date -u` observation. **Not** coordinator receipt. |
| `coordinator_observed_now` | `2026-09-01T05:17:41Z` | Sol/Grok message delivery via `date -u`. |
| `recorded_at_utc` | `2026-09-01T05:20:00Z` | reviewer-supplied. **Preserve.** Unverified / future-dated. Do not backdate or replace. |

There is **no** coordinator-receipt timestamp. Do not invent one.

## Chronology (FACT)

Both host observations precede the reviewer stamp:

`2026-09-01T05:16:15Z` < `2026-09-01T05:17:41Z` < `2026-09-01T05:20:00Z`

`recorded_at_utc` is therefore **unverified-future-dated** relative to
both labeled host clocks. `recorded_at_utc_host_verified` is `false`.

## Required of post-fix closure reviewer

Verify **source labels**, not only order:

1. `recorded_at_utc` remains exactly `2026-09-01T05:20:00Z`.
2. `2026-09-01T05:16:15Z` is attributed as sibling Codex supervisor
   host `date -u`, **not** coordinator receipt.
3. `2026-09-01T05:17:41Z` is attributed as `coordinator_observed_now`
   from Sol/Grok message delivery via `date -u`.
4. Both precede `05:20:00Z`.
5. No silent backdate or replacement of `recorded_at_utc`.

Reject closure if either host stamp is still labeled coordinator
receipt, or if `recorded_at_utc` was rewritten.

Do not edit raw 047. No build, same-drv `--check`, AC6, history
rewrite, or push.
