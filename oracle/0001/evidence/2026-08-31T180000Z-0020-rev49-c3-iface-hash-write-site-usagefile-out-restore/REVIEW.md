<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review request — 180000Z write-site UsageFile `$out` restore

## Scope

Read-only adversarial review of evidence package
`oracle/0001/evidence/2026-08-31T180000Z-0020-rev49-c3-iface-hash-write-site-usagefile-out-restore/`.

## Claim under review (treat as hypothesis until ACCEPT)

1. **FACT (production input):** For the 50 deep-sample host-shadow modules, check
   stored `mi_iface_hash` equals the 9.14 fingerprint of
   `(mi_mod_hash, mi_self_recomp_info, mi_deps)` after restoring only the check
   realization `$out` hash token into `UsageFile` paths on the decoded check
   iface (controls: baseline consistent; as-is check ≠ check stored; neg subst
   ≠ check stored).
2. **INFERENCE (write ordering):** Hash was stamped while UsageFile paths named
   check `$out`; written `.hi` retains baseline `$out` without recompute.
3. **Not claimed:** Exact code locus; permission to implement or Rule-14.

## Reviewer ask

- ACCEPT / ACCEPT-WITH-ERRATA / REJECT whether (1) is FACT-grade and whether
  (2) is sufficient to name a **causal lever** authorizing a **minimal**
  ordering/recompute fix proposal.
- If lever accepted: whether `fix_permitted` may become true for that
  minimal surface only (stabilize `$out` in UsageFile before hash **or**
  recompute hash after path finalization). Exact patch still requires a
  separate implementation review.
- Confirm: no Rule-14, build, push, or AC6 until explicitly granted.

## Permissions (current)

`implementation_permitted` / `fix_permitted` / `retry_permitted` /
`build_permitted` / `rule14_permitted` / AC6 / push = **false**.

## Review status

**ACCEPT-WITH-ERRATA** recorded in `review.json` (independent subagent).
Production-input FACT accepted; write-ordering INFERENCE; `causal_lever_proven=false`;
`fix_permitted=false`. Continue read-only locus pinning. No Rule-14.
