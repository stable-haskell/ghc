-- See System.FilePath.Posix: base's System.FilePath is the single
-- provider. Windows-flavoured predicates are only used by Cabal's
-- path checks (e.g. isValid); on the Posix hosts stage1 builds on,
-- base's runtime-selected behaviour is the Posix one.
module System.FilePath.Windows (module System.FilePath) where

import System.FilePath
