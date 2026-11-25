-- SPDX-License-Identifier: Apache-2.0
-- | Zero-cost @.dyn_o -> .o@ and @.dyn_hi -> .hi@ symlink shim for legacy
-- @--emit-legacy-hi -dynamic-too@ invocations.
--
-- Unmodified Cabal\/Hadrian build plans expect four artifacts per module
-- (@.o@, @.dyn_o@, @.hi@, @.dyn_hi@). @jvm-ghc@ compiles once (@1x@ codegen
-- everywhere: unified single-pass PIC) and satisfies the legacy paths with
-- symlinks, never with a second compilation pass. Any pre-existing regular
-- @.dyn_o@\/@.dyn_hi@ file is treated as evidence of a forbidden second
-- pass and refused loudly instead of overwritten.
module WayDynShim
  ( DynTooShim (..)
  , planDynTooShim
  , applyDynTooShim
  , verifyDynTooShim
  , countMaterializedArtifacts
  ) where

import Control.Exception (SomeException, try)
import qualified Data.ByteString as B
import System.Directory
  ( doesFileExist
  , getSymbolicLinkTarget
  , pathIsSymbolicLink
  )
import System.FilePath ((</>), (<.>), takeDirectory, takeFileName)
import qualified System.Posix.Files as Posix

-- | One legacy compatibility link: 'shimLink' must resolve to 'shimSource'.
data DynTooShim = DynTooShim
  { shimSource :: FilePath
  , shimLink :: FilePath
  } deriving (Eq, Show)

-- | Pure shim plan for one module: @<dir>/<mod>.dyn_o -> <mod>.o@ and
-- @<dir>/<mod>.dyn_hi -> <mod>.hi@. The link target is the bare file name
-- so the output directory stays relocatable.
planDynTooShim :: FilePath -> String -> [DynTooShim]
planDynTooShim outDir baseName =
  [ DynTooShim
      { shimSource = outDir </> baseName <.> "o"
      , shimLink = outDir </> baseName <.> "dyn_o"
      }
  , DynTooShim
      { shimSource = outDir </> baseName <.> "hi"
      , shimLink = outDir </> baseName <.> "dyn_hi"
      }
  ]

-- | Create every planned symlink. Idempotent: a link that already points
-- at the expected source is left alone. Fails closed when the single-pass
-- invariant is violated: a missing source (nothing was compiled) or a
-- pre-existing non-link artifact (a second compilation pass materialized
-- it) both refuse with a naming diagnostic.
applyDynTooShim :: [DynTooShim] -> IO (Either String ())
applyDynTooShim [] = return (Right ())
applyDynTooShim (shim : rest) = do
  step <- applyOne shim
  case step of
    Left err -> return (Left err)
    Right () -> applyDynTooShim rest
  where
    applyOne :: DynTooShim -> IO (Either String ())
    applyOne entry = do
      srcExists <- doesFileExist (shimSource entry)
      if not srcExists
        then
          return
            ( Left
                ( "WayDynShim: missing codegen output "
                    ++ shimSource entry
                    ++ " (compile once before shimming)"
                )
            )
        else do
          linkState <- try (pathIsSymbolicLink (shimLink entry)) :: IO (Either SomeException Bool)
          case linkState of
            Right True -> do
              targetState <- try (getSymbolicLinkTarget (shimLink entry)) :: IO (Either SomeException FilePath)
              case targetState of
                Right target
                  | target == takeFileName (shimSource entry) -> return (Right ())
                  | otherwise ->
                      return
                        ( Left
                            ( "WayDynShim: "
                                ++ shimLink entry
                                ++ " already links to "
                                ++ target
                                ++ " (expected "
                                ++ takeFileName (shimSource entry)
                                ++ ")"
                            )
                        )
                Left _ ->
                  return (Left ("WayDynShim: cannot read link " ++ shimLink entry))
            _ -> do
              occupied <- doesFileExist (shimLink entry)
              if occupied
                then
                  return
                    ( Left
                        ( "WayDynShim: refusing to overwrite regular file "
                            ++ shimLink entry
                            ++ " (a second compilation pass materialized it; 1x codegen only)"
                        )
                    )
                else do
                  created <- try (Posix.createSymbolicLink (takeFileName (shimSource entry)) (shimLink entry)) :: IO (Either SomeException ())
                  case created of
                    Right () -> return (Right ())
                    Left err ->
                      return (Left ("WayDynShim: cannot link " ++ shimLink entry ++ ": " ++ show err))

-- | Verify every planned link: it must be a symlink whose resolved bytes
-- are identical to the source's. Symlink-ness (not merely content
-- equality) is the @1x@-codegen evidence: a second pass would leave a
-- regular file here.
verifyDynTooShim :: [DynTooShim] -> IO (Either String ())
verifyDynTooShim [] = return (Right ())
verifyDynTooShim (shim : rest) = do
  step <- verifyOne shim
  case step of
    Left err -> return (Left err)
    Right () -> verifyDynTooShim rest
  where
    verifyOne :: DynTooShim -> IO (Either String ())
    verifyOne entry = do
      linkState <- try (pathIsSymbolicLink (shimLink entry)) :: IO (Either SomeException Bool)
      case linkState of
        Right True -> do
          targetState <- try (getSymbolicLinkTarget (shimLink entry)) :: IO (Either SomeException FilePath)
          case targetState of
            Left _ -> return (Left ("WayDynShim: cannot read link " ++ shimLink entry))
            Right target -> do
              let resolved = takeDirectory (shimLink entry) </> target
              srcBytes <- try (B.readFile (shimSource entry)) :: IO (Either SomeException B.ByteString)
              dstBytes <- try (B.readFile resolved) :: IO (Either SomeException B.ByteString)
              case (srcBytes, dstBytes) of
                (Right src, Right dst)
                  | src == dst -> return (Right ())
                  | otherwise ->
                      return
                        ( Left
                            ( "WayDynShim: "
                                ++ shimLink entry
                                ++ " resolves to different bytes than "
                                ++ shimSource entry
                            )
                        )
                _ ->
                  return
                    ( Left
                        ( "WayDynShim: cannot read shim pair "
                            ++ shimSource entry
                            ++ " / "
                            ++ shimLink entry
                        )
                    )
        _ ->
          return
            ( Left
                ( "WayDynShim: "
                    ++ shimLink entry
                    ++ " is not a symlink (second compilation pass output?)"
                )
            )

-- | Count shim paths (sources and links alike) that exist as materialized
-- non-symlink files. A correct single-pass build reports exactly the
-- sources (@.o@ + @.hi@ = 2 per module); any regular @.dyn_o@\/@.dyn_hi@
-- file raises the count and proves a forbidden second pass ran.
countMaterializedArtifacts :: [DynTooShim] -> IO Int
countMaterializedArtifacts shims = go (concatMap pairPaths shims) 0
  where
    pairPaths :: DynTooShim -> [FilePath]
    pairPaths entry = [shimSource entry, shimLink entry]
    go :: [FilePath] -> Int -> IO Int
    go [] total = return total
    go (path : rest) total = do
      linkState <- try (pathIsSymbolicLink path) :: IO (Either SomeException Bool)
      case linkState of
        Right True -> go rest total
        _ -> do
          exists <- doesFileExist path
          if exists then go rest (total + 1) else go rest total
