<!-- SPDX-License-Identifier: Apache-2.0 -->
# Write-locus pin — optp `.hi` production path (190000Z)

Read-only locus-pinning after 180000Z ACCEPT-WITH-ERRATA (F1–F3): production
input FACT (UsageFile `$out` token), write-ordering INFERENCE, lever closed.

## Method

1. Trace `nix/optp_out_stable.py` from argv transform → GHC exec → copy-back
   with exact line cites (`source-cites/optp_line_cites.json`).
2. Bounded fixtures only (no nix build): stabilize same-`$out` vs sticky
   baseline `-I`, copy-back byte identity, static ban on post-write `.hi`
   mutation symbols (`fixtures/run_locus_fixtures.py`).
3. Score four hypotheses against source + fixtures + preserved Base.hi tokens.

## Non-goals

No implementation, Rule-14, build, push, or AC6 claim.
