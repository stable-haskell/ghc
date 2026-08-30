<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review: UsageFile `$out` stabilization (132000Z)

Bound head: `d60b3cb` (trailer-cleaned rewrite of 114900Z evidence). Parent proof: `114900Z` opaque iface-hash ↔ UsageFile `$out` divergence.

## Verdict

**DO_NOT_IMPLEMENT.** Rule-14 blocked. No Option A broaden. AC6 false. No push.

## Candidates

| ID | Result |
|----|--------|
| C1 stabilize header path before `mi_usages` hash | REJECT_BLOCKED — rts-headers not materialized by optp; package-db / empty-SHADOW gap; needs Platform CG argv + CPP `-I` order |
| C2 recompute iface hash after path normalization | REJECT — unproven `writeBinIface` identity; realization-timed; bootstrap-formula coupled |
| C3 smaller locus | REJECT — none verified; do not broaden Paths placeholder |

## Allowlist

Empty until unblocked. Provisional (after CG argv proves `-I` present): extend-only
`nix/optp_out_stable.py` materialize predicates / `map_path` / `rewrite_include_path`.

## Next

Bounded Platform-module CG argv capture → fresh review of one locus → only then implement + Rule-14.
