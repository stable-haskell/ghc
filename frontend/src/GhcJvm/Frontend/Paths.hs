-- SPDX-License-Identifier: Apache-2.0
-- | Where the oracle's GHC library directory is.
--
-- The committed value is 'Nothing': a development build passes
-- @--ghc-libdir@. The Nix build (nix/ghc-jvm-frontend.nix) replaces this
-- module with the oracle's store path, so the installed binary needs no flag.
module GhcJvm.Frontend.Paths (ghcLibdir) where

ghcLibdir :: Maybe FilePath
ghcLibdir = Nothing
