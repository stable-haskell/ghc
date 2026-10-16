-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Constructor-domain @whereFrom#@ fixture (0028-wherefrom).
--
-- A single unboxed-field constructor 'Probe' ('Probe Int#'), a 'NOINLINE'
-- runtime builder, a scrutinising value projection, a raw 'whereFrom#'
-- hit-flag observer over a 72-byte 'InfoProvEnt' buffer, and a
-- 'GHC.InfoProv.whereFrom' provenance observer. Inputs derive from the
-- runtime selector so constant folding cannot collapse the shapes at
-- either @-O0@ or @-O1@.
--
-- Native expectations (@-O0@/@-O1@ with @-finfo-table-map@) are recorded
-- by the integrator from the pinned oracle (see @README.md@); this slice
-- typechecks the fixture only. The value-projection rows are
-- by-construction predictions, UNVERIFIED until that capture; the
-- flag/provenance rows are pending oracle observations.
module WhereFromEntry (entry, flagEntry, infoEntry) where

import GHC.Exts
import GHC.Prim
import GHC.IO (IO (..))
import Foreign.Marshal.Alloc (allocaBytes)
import GHC.InfoProv (InfoProv (..), whereFrom)

-- | Single-word probe constructor: @field_reps [int]@.
data Probe = Probe Int#

{-# NOINLINE mkProbe #-}
mkProbe :: Int# -> Probe
mkProbe n = Probe n

-- | Scrutinising value projection (by construction: identity on the input).
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case mkProbe n of Probe v -> v

-- | Raw @whereFrom#@ hit flag over a 72-byte native buffer.
{-# NOINLINE flagEntry #-}
flagEntry :: Int# -> IO Int
flagEntry n = case mkProbe n of
  p -> allocaBytes 72 (\(Ptr buf#) ->
    IO (\s0 -> case whereFrom# p buf# s0 of
      (# s1, flag #) -> (# s1, I# flag #)))

-- | 'GHC.InfoProv.whereFrom' provenance observation. Prints the full
-- native 'GHC.InfoProv.InfoProv' field set (pinned oracle
-- @ghc-internal-9.1400.0@ interface: @ipName@, @ipDesc@, @ipTyDesc@,
-- @ipLabel@, @ipUnitId@, @ipMod@, @ipSrcFile@, @ipSrcSpan@); no
-- addresses are printed (the record carries none).
{-# NOINLINE infoEntry #-}
infoEntry :: Int# -> IO String
infoEntry n = case mkProbe n of
  p -> do
    hit <- whereFrom p
    pure (case hit of
      Nothing -> "miss"
      Just wf -> "hit"
        ++ " name=" ++ ipName wf
        ++ " desc=" ++ show (ipDesc wf)
        ++ " ty=" ++ ipTyDesc wf
        ++ " label=" ++ ipLabel wf
        ++ " unit=" ++ ipUnitId wf
        ++ " module=" ++ ipMod wf
        ++ " file=" ++ ipSrcFile wf
        ++ " span=" ++ ipSrcSpan wf)
