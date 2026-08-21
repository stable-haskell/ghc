-- SPDX-License-Identifier: Apache-2.0
-- Excerpt: stable-haskell/ghc 2c2ebfa8 compiler/GHC/Unit/Finder.hs
-- Home-package source search used for --make module names.
-- DynFlags.importPaths default is ["."] (GHC.Driver.DynFlags).
-- Bare -i (OptPrefix addImportPath "") clears importPaths.

source_exts =
  [ (os "hs",    ...)
  , (os "lhs",   ...)
  , (os "hsig",  ...)
  , (os "lhsig", ...)
  ]

-- compilation manager: search importPaths for source_exts
-- one-shot: look for .hi only (wrap still requires a source file
-- for CPP primary-source dirname; fail closed on .hi-only)

addImportPath "" = importPaths = []
addImportPath p  = importPaths ++ splitPathList p
