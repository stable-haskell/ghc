module A
  ( {-# DEPRECATED "Use maxAlpha instead" #-} minAlpha
  , {-# DEPRECATED "Use minAlpha instead" #-} maxAlpha
  ) where

-- Reproduces the ROOT1 export-warning determinism bug: two distinct export
-- items each carry their own DEPRECATED pragma. GHC.Tc.Gen.Export's
-- aggregate_warnings sorted these entries with `Ord Name` (Unique order,
-- see Note [Unique Determinism] in GHC.Types.Unique) before the fix, so the
-- two warning entries could land in either relative order in `mi_warns`,
-- changing the interface's ABI hash even though the source and semantics
-- are unchanged.
--
-- Real-world instance this reproducer stands in for: base:Data.Enum's
-- Bounded(..) export (minBound / maxBound) swapped DEPRECATED-entry order
-- between builds, flipping base's `abi:` field in package.conf.d and
-- package.cache under -j.

minAlpha :: Int
minAlpha = 0

maxAlpha :: Int
maxAlpha = 1
