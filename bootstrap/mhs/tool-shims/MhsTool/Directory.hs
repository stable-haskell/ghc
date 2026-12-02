-- Re-exports of `System.Directory` for the MicroHs stage1 tool builds.
--
-- MicroHs `base` now provides `findExecutable`, `XdgDirectory`,
-- `getXdgDirectory`, and `getAppUserDataDirectory` itself (see
-- bootstrap/mhs/pkg-overlay/base/0001-stage1-library-apis.patch), so this
-- module only re-exports them under the `MhsTool` name hsc2hs imports.
module MhsTool.Directory
  ( findExecutable
  , XdgDirectory(..)
  , getXdgDirectory
  , getAppUserDataDirectory
  ) where

import System.Directory
  ( XdgDirectory(..)
  , findExecutable
  , getAppUserDataDirectory
  , getXdgDirectory
  )
