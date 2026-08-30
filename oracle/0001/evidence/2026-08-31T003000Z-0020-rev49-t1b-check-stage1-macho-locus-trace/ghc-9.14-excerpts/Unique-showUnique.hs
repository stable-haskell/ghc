-- SPDX-License-Identifier: BSD-3-Clause
-- Excerpt from /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Types/Unique.hs (GHC upstream); for evidence only.
-- start_line≈303

showUnique :: Unique -> String
showUnique uniq
  = tagStr ++ w64ToBase62 u
  where
    (tag, u) = unpkUnique uniq
    -- Avoid emitting non-printable characters in pretty uniques.
    -- See #25989.
    tagStr
      | tag < 'A' || tag > 'z' = show (ord tag) ++ "_"
      | otherwise              = [tag]

pprUniqueAlways :: IsLine doc => Unique -> doc
-- The "always" means regardless of -dsuppress-uniques
-- It replaces the old pprUnique to remind callers that
-- they should consider whether they want to consult
-- Opt_SuppressUniques
pprUniqueAlways u
  = text (showUnique u)
{-# SPECIALIZE pprUniqueAlways :: Unique -> SDoc #-}
{-# SPECIALIZE pprUniqueAlways :: Unique -> HLine #-} -- see Note [SPECIALIZE to HDoc] in GHC.Utils.Outputable

instance Outputable Unique where
    ppr = pprUniqueAlways

instance Show Unique where
