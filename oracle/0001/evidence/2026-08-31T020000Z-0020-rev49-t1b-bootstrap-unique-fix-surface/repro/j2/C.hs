module C where
import A (aVal)
import B (bVal)
-- CAF that references both A and B so SRT should mention both closures.
{-# NOINLINE caf #-}
caf :: Int
caf = aVal 1 + bVal 2
