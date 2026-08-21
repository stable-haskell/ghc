-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt github:stable-haskell/ghc stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
-- compiler/GHC/Iface/Recomp.hs lines 1462-1473
-- ABI/mod_hash from decls, exports, orphan_like, anns, warns
  -- the ABI hash depends on:
  --   - decls
  --   - export list
  --   - orphans
  --   - deprecations
  --   - flag abi hash
  let !mod_hash = computeFingerprint putNameLiterally
                      (sort (map fst decls_w_hashes),
                       exported_avails_hash,
                       orphan_like_hash,  -- includes orphan_hash
                       ann_fn AnnModule,
                       warns)
