-- SPDX-License-Identifier: Apache-2.0
-- Excerpt: cabal 01d053ac Cabal/src/Distribution/Simple/Program/GHC.hs
-- renderGhcOptions emits files then module names at the end (extra after).
-- ghcInvocation uses programInvocationCwd (process cwd = package srcdir);
-- it does not pass GHC -working-dir.

["-i" | flagBool ghcOptSourcePathClear]
["-i" ++ u dir | dir <- flags ghcOptSourcePath]
concat [ ["-optP-include", "-optP" ++ u inc] | inc <- flags ghcOptCppIncludes ]
map u $ flags ghcOptInputFiles
concat [["-x", "hs", u script] | script <- flags ghcOptInputScripts]
[prettyShow modu | modu <- flags ghcOptInputModules]

-- Build.Modules: ghcOptMode = GhcModeMake, ghcOptInputModules = all
-- library modules (e.g. Dummy, GHC.Id). Dummy argv leftover is "Dummy".
