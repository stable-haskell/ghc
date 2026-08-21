-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt github:stable-haskell/ghc stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
-- compiler/GHC/Iface/Binary.hs lines 178-194
-- extFields_p_rel = getRelBin immediately after header
getIfaceWithExtFields :: NameCache -> ReadBinHandle -> IO ModIface
getIfaceWithExtFields name_cache bh = do
  -- Start offset for the byte array that contains the serialised 'ModIface'.
  start <- tellBinReader bh
  extFields_p_rel <- getRelBin bh

  mod_iface <- getWithUserData name_cache bh

  seekBinReaderRel bh extFields_p_rel
  extFields <- get bh
  -- Store the 'ModIface' byte array, so that we can avoid serialisation if
  -- the 'ModIface' isn't modified.
  -- See Note [Sharing of ModIface]
  modIfaceBinData <- freezeBinHandle bh start
  pure $ mod_iface
    & set_mi_ext_fields extFields
    & set_mi_hi_bytes (FullIfaceBinHandle $ Strict.Just modIfaceBinData)
