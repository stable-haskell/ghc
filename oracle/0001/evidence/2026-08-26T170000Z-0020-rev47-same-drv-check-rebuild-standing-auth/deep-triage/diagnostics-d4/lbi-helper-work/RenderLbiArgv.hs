{-# LANGUAGE OverloadedStrings #-}
-- SPDX-License-Identifier: Apache-2.0
-- Bounded diagnostic: deserialize setup-config LocalBuildInfo and render
-- library compile argv via Cabal's own componentGhcOptions/renderGhcOptions.
-- Does not invent argv. Does not mutate preserved trees.

module Main where

import Data.List (intercalate)
import Distribution.PackageDescription
  ( explicitLibModules
  , libBuildInfo
  , package
  )
import Distribution.Pretty (prettyShow)
import Distribution.Simple.Compiler (compilerFlavor, showCompilerId)
import Distribution.Simple.Configure (tryGetConfigStateFile)
import qualified Distribution.Simple.GHC as SGHC
import Distribution.Simple.LocalBuildInfo
  ( LocalBuildInfo (..)
  , buildDir
  , componentBuildDir
  , withLibLBI
  )
import qualified Distribution.Simple.Program.GHC as PGHC
import Distribution.Utils.Path
  ( getSymbolicPath
  , interpretSymbolicPathCWD
  , makeSymbolicPath
  )
import Distribution.Verbosity (VerbosityLevel(..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [setupConfigPath, outPrefix] -> run setupConfigPath outPrefix
    _ -> do
      hPutStrLn stderr "usage: RenderLbiArgv SETUP_CONFIG OUT_PREFIX"
      exitFailure

run :: FilePath -> FilePath -> IO ()
run setupConfigPath outPrefix = do
  er <- tryGetConfigStateFile Nothing (makeSymbolicPath setupConfigPath)
  case er of
    Left e -> do
      hPutStrLn stderr ("LBI_DESERIALIZE_FAIL: " ++ show e)
      writeFile (outPrefix ++ ".error.txt") (show e)
      exitFailure
    Right lbi -> do
      let pkg = localPkgDescr lbi
          pkgId = prettyShow (package pkg)
      writeFile (outPrefix ++ ".meta.txt") $
        unlines
          [ "package=" ++ pkgId
          , "compiler=" ++ showCompilerId (compiler lbi)
          , "compilerFlavor=" ++ show (compilerFlavor (compiler lbi))
          , "hostPlatform=" ++ show (hostPlatform lbi)
          , "buildDir=" ++ getSymbolicPath (buildDir lbi)
          , "setupConfig=" ++ setupConfigPath
          ]
      withLibLBI pkg lbi $ \lib clbi -> do
        let bi = libBuildInfo lib
            odir = componentBuildDir lbi clbi
            opts = SGHC.componentGhcOptions Normal lbi bi clbi odir
            argv = PGHC.renderGhcOptions (compiler lbi) (hostPlatform lbi) opts
            mods = map prettyShow (explicitLibModules lib)
            odirAbs = interpretSymbolicPathCWD odir
            optPIncludes =
              [ drop (length ("-optP" :: String)) b
              | (a, b) <- zip argv (drop 1 argv)
              , a == "-optP-include"
              ]
        writeFile (outPrefix ++ ".argv.txt") (unlines argv)
        writeFile (outPrefix ++ ".modules.txt") (unlines mods)
        writeFile (outPrefix ++ ".odir.txt") (odirAbs ++ "\n")
        writeFile (outPrefix ++ ".summary.txt") $
          unlines
            [ "component=lib"
            , "moduleCount=" ++ show (length mods)
            , "argvCount=" ++ show (length argv)
            , "odir=" ++ odirAbs
            , "hasOptPInclude=" ++ show (any (== "-optP-include") argv)
            , "optPIncludePaths=" ++ intercalate "|" optPIncludes
            ]
        putStrLn ("OK " ++ pkgId ++ " argv=" ++ show (length argv) ++ " modules=" ++ show (length mods))
