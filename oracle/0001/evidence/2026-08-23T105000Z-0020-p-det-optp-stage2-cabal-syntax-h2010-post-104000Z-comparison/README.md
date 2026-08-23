<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 post-104000Z root-cause comparison + diagnostic capture proposal (105000Z)

Bounded no-build comparison of committed 104000Z Cabal-syntax host log/argv
class against 790000Z, 860000Z, 900000Z, 920000Z, and 940000Z evidence and
wired helper `594d9b63…` control flow.

**FACT (104000Z authoritative):** libffi rsp falsifier met; stage2-host
Cabal-syntax H2010 falsifier evaluated and not met; package log
`9bf3ccec…`; incomplete out `pxnbg7z82…` preserved.

**INFERENCE:** Identical host log hash masks gate movement; offline pxnb forensic
replay passes on `594d9b63…` but production leaves shadow header without
`ghc.*.rsp`. Next falsifier: one diagnostic capture ord=1 on wired helper to
name the exact `approved_shadow_relative_*` / rsp gate.

No wire, no Nix, no semantic change in this slice.
