module GHC.IO (unsafeUnmask, uninterruptibleMask_, IO(IO), catchException, unsafeDupablePerformIO, unsafePerformIO) where
import Control.Exception
import GHC.Exts
import System.IO.Unsafe (unsafeDupablePerformIO, unsafePerformIO)

catchException :: Exception e => IO a -> (e -> IO a) -> IO a
catchException = catch
