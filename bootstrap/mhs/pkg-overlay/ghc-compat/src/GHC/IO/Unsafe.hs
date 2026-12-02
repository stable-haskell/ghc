module GHC.IO.Unsafe (module System.IO.Unsafe, noDuplicate) where

import System.IO.Unsafe

-- There is no parallel evaluation in the bootstrap runtime.
noDuplicate :: IO ()
noDuplicate = pure ()
