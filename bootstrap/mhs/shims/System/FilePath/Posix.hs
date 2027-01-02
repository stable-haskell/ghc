-- MicroHs base provides System.FilePath directly (Posix/Windows
-- behaviour selected at runtime). This shim stands in for the
-- filepath package's System.FilePath.Posix, which stage1 code
-- (ghc-pkg, Cabal) imports. The filepath package's System.FilePath
-- re-export does not define System.FilePath.isPathSeparator, which
-- base's System.Directory references by that name, so base is the
-- sole provider of System.FilePath itself (see build_toolchain).
module System.FilePath.Posix (module System.FilePath) where

import System.FilePath
