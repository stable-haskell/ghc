<!-- SPDX-License-Identifier: Apache-2.0 -->
# C3 causal attribution — det-src `.hi` byte diffs + coarse non-`.hi` (150000Z)

Bounded read-only causal attribution on preserved outs `hm27f8b1…` vs `1zczfqng…`.

Scope (from 140000Z ACCEPT-WITH-ERRATA / `design_proposal_permitted`):

1. The **200** det-src `.hi` previously labeled `semantic_hashes_equal_byte_diff`.
   Corrected: 9140 prints `interface hash` (not `iface hash`); 140000Z parser missed
   it. Reclassify and attribute interface-hash drift vs ABI/src/opt equality.
2. Non-`.hi` coarse bucket: **118 = prior 140000Z `other_binary_or_text` (111) plus
   `text_or_binary_with_store_embed` (7)** under the 150000Z folded coarse classifier —
   not basename edge cases. Refined to cabal cache/plan/exec content beyond store spelling.

Cites 140000Z isolation and review. No build, retry, implementation, or fix naming.
AC6 false. No push.

Review F1–F4 closed by regenerating all JSON from `run_attribution.py` alone
(`design_proposal_permitted=true`; offset-13 BE32 wording remains inference only).
