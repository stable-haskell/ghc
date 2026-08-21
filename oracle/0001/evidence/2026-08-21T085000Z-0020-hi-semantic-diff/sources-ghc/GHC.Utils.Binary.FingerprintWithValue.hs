-- SPDX-License-Identifier: BSD-3-Clause
-- excerpt github:stable-haskell/ghc stable-ghc-9.14 2c2ebfa8a18a017f023d3681efc98e6731281abd
-- compiler/GHC/Utils/Binary.hs lines 1969-1995
-- fingerprint stored even when value is Nothing
{- Note [FingerprintWithValue]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
FingerprintWithValue is a wrapper which allows us to store a fingerprint and
optionally the value which was used to create the fingerprint.

This is useful for storing information in interface files, where we want to
store the fingerprint of the interface file, but also the value which was used
to create the fingerprint (e.g. the DynFlags).

The wrapper is useful to ensure that the fingerprint can be read quickly without
having to deserialise the value itself.
-}

-- | A wrapper which allows us to store a fingerprint and optionally the value which
-- was used to create the fingerprint.
data FingerprintWithValue a = FingerprintWithValue !Fingerprint (Maybe a)
  deriving Functor

instance Binary a => Binary (FingerprintWithValue a) where
  put_ bh (FingerprintWithValue fp val) = do
    put_ bh fp
    lazyPutMaybe bh val

  get bh = do
    fp <- get bh
    val <- lazyGetMaybe bh
    return $ FingerprintWithValue fp val
