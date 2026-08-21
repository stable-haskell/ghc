-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt github:stable-haskell/ghc stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
-- compiler/GHC/Iface/Recomp.hs lines 1213-1224
-- iface_hash = computeFingerprint (ABI, self_recomp, deps)
  -- The interface hash depends on:
  --   - the ABI hash, plus
  --   - the things which can affect whether a module is recompiled
  --   - the module level annotations,
  --   - deps (home and external packages, dependent files)
  let !iface_hash = computeFingerprint putNameLiterally
                        (mi_abi_mod_hash abiHashes,
                         mi_self_recomp_info iface0,
                         mi_deps iface0)

  let final_iface = completePartialModIface iface0 iface_hash
                     sorted_decls sorted_extra_decls abiHashes caches
