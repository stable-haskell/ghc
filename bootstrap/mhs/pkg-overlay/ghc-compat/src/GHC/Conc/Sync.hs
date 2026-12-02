-- GHC compatibility
module GHC.Conc.Sync(STM, TVar, newTVar, newTVarIO, readTVar, writeTVar, sharedCAF, numCapabilities) where
import Control.Concurrent.STM
import Foreign.Ptr (Ptr)

-- The bootstrap is statically linked and has one capability.
sharedCAF :: a -> (Ptr a -> IO (Ptr a)) -> IO a
sharedCAF value _ = pure value

numCapabilities :: Int
numCapabilities = 1
