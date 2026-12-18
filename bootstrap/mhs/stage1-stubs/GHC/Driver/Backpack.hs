-- mhs Stage 1 stub (bootstrap/mhs/stage1-stubs): shadows compiler/GHC/Driver/Backpack.hs.
--
-- 'ghc --backpack' is not needed to build Stage 2. GHC.Driver.Backpack.Syntax
-- (used by Parser.y) is untouched.
module GHC.Driver.Backpack (doBackpack) where

import GHC.Prelude
import GHC.Driver.Monad (Ghc)
import GHC.Utils.Panic (throwGhcException, GhcException(CmdLineError))

-- | Entry point to compile a Backpack file.
doBackpack :: [FilePath] -> Ghc ()
doBackpack _ = throwGhcException (CmdLineError "--backpack is not supported by the mhs Stage 1 compiler")
