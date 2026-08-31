<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review request — 200000Z Nix check self-ref remap

## Scope

`oracle/0001/evidence/2026-08-31T200000Z-0020-rev49-c3-iface-hash-nix-check-selfref-remap/`

## Claims

1. **FACT:** Reverse equal-length `hm27…→1zcz…` byte subst on preserved check
   `.hi` restores `mi_iface_hash` self-consistency (50/50 + Base.hi controls).
2. **FACT:** Check build log used `$out=1zcz…`; Nix docs/source perform
   scratch→canonical `RewritingSink` rewrite after the builder.
3. **INFERENCE:** Nix remap alone yields the preserved baseline-`$out` body with
   stale check-`$out` hash; intra-GHC mutation not required (unfalsified without
   pre-final capture).
4. Permissions remain false until review accepts a **causal lever** and permits
   only a minimal fix.

## Ask

ACCEPT / ACCEPT-WITH-ERRATA / REJECT. Especially: is `causal_lever_proven`
warranted for a minimal “no absolute `$out` self-ref in UsageFile before write”
(or equivalent) fix surface, or still mechanism-without-lever?

## Review status

**ACCEPT-WITH-ERRATA** in `review.json`. Reverse-rewrite consistency FACT;
Nix remap sufficient for token/hash residual; mechanism ≠ lever; all
permission bits false. No Rule-14.

