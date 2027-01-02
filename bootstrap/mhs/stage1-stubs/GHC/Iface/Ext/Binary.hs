-- mhs Stage 1 stub (bootstrap/mhs/stage1-stubs): shadows compiler/GHC/Iface/Ext/Binary.hs.
module GHC.Iface.Ext.Binary
  ( HieFileResult(..)
  , readHieFile
  , writeHieFile
  ) where

import GHC.Prelude
import GHC.Iface.Ext.Types (HieFile)
import GHC.Utils.Panic (panic)

newtype HieFileResult = HieFileResult { hie_file_result :: HieFile }

readHieFile :: nameCache -> FilePath -> IO HieFileResult
readHieFile _ _ = panic "readHieFile: HIE is not supported by the mhs Stage 1 compiler"

writeHieFile :: FilePath -> HieFile -> IO ()
writeHieFile _ _ = panic "writeHieFile: HIE is not supported by the mhs Stage 1 compiler"
