-- excerpt /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Utils/Binary.hs lines 1969-1995
-- Fingerprint stored even when value is Nothing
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
