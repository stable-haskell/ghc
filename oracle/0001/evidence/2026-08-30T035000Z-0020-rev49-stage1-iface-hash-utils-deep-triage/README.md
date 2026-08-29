<!-- SPDX-License-Identifier: Apache-2.0 -->
# Rev49 Utils.hi → Paths_Cabal out-hash causal triage (035000Z)

Read-only deep show-iface of residual representative
`Distribution/Simple/Utils.hi` on `3h1j8bps` vs `yw2v17c`.

## Chain
1. Utils.hi: only interface hash field differs; after strip, sole PPR diff is
   `Paths_Cabal` import fingerprint (= Paths_Cabal ABI hash).
2. Paths_Cabal.hi: ABI + iface + src_hash differ; flags equal.
3. Check `src_hash` == md5(Paths_Cabal.hs with `yw2v17c` out hash).
4. On-disk Paths_Cabal.hs identical across outs and uses `3h1j8bps` (sticky).

## Causal class
`stage1_paths_cabal_out_store_hash_self_reference`

AC6 false. No build/fix. No D12 naming. No push.
