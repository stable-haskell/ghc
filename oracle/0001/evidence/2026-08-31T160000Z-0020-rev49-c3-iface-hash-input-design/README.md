<!-- SPDX-License-Identifier: Apache-2.0 -->
# C3 iface-hash-input design — host-shadow det-src `.hi` (160000Z)

Bounded **read-only design** authorized by 150000Z
`design_proposal_permitted=true` (F1–F4 closed).

## Scope

Characterize **why** `interface hash` differs for the 200 det-src
`.p-det-optp-out-stable` host-shadow `.hi` where ABI/src/opt (and printed
sibling hashes) match and import-usage fingerprint sets match — without
naming a fix, launching a build, or claiming a causal lever.

Preserved outs only: baseline `hm27f8b1…` vs check `1zczfqng…`.

## Non-goals

- No implementation, recipe edit, Rule-14, retry, or AC6 claim
- No elevation of offset-13 BE32 inference to a lever
- No non-hi cabal-cache fix work in this slice

## Cites

- `2026-08-31T150000Z-0020-rev49-c3-causal-attribution-byte-diff-nonhi`
- `2026-08-21T085000Z-0020-hi-semantic-diff/sources-ghc/GHC.Iface.Recomp.iface_hash.hs`
- `2026-08-30T114900Z-0020-rev49-opaque-iface-hash-usagefile-out-divergence` (prior UsageFile/$out edge on a different residual class)
