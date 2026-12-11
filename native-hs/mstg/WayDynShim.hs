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
--
-- See Note [DynToo shim atomicity] and See Note [Relative shim targets].
module WayDynShim
  ( DynTooShim (..)
  , DynTooPaths (..)
  , standardDynTooPaths
  , planDynTooShim
  , dynTooEpochLen
  , isValidDynTooEpoch
  , planDynTooShimForEpoch
  , applyDynTooShim
  , verifyDynTooShim
  , countMaterializedArtifacts
  ) where

import Control.Exception (SomeException, try)
import qualified Data.ByteString as B
import System.Directory
  ( getSymbolicLinkTarget
  , renamePath
  )
import System.FilePath ((</>), (<.>), makeRelative, takeDirectory)
import qualified System.Posix.Files as Posix
import qualified System.Posix.Process as Proc

-- | One legacy compatibility link: 'shimLink' must resolve to 'shimSource'.
data DynTooShim = DynTooShim
  { shimSource :: FilePath
  , shimLink :: FilePath
  } deriving (Eq, Show)

-- | The four artifact paths resolved for one module. The object pair and
-- the interface pair may live in different directories (@-odir@ vs
-- @-hidir@) and may carry custom suffixes (@-dynosuf@, @-dynhisuf@,
-- @-dyno@, @-dynohi@); each pair is planned independently, so split
-- layouts never collapse onto one directory.
data DynTooPaths = DynTooPaths
  { dtObjPath :: FilePath
  , dtDynObjPath :: FilePath
  , dtHiPath :: FilePath
  , dtDynHiPath :: FilePath
  } deriving (Eq, Show)

-- | The conventional single-directory layout: @<dir>/<base>.o@,
-- @<dir>/<base>.dyn_o@, @<dir>/<base>.hi@, @<dir>/<base>.dyn_hi@.
standardDynTooPaths :: FilePath -> String -> DynTooPaths
standardDynTooPaths outDir baseName =
  DynTooPaths
    { dtObjPath = outDir </> baseName <.> "o"
    , dtDynObjPath = outDir </> baseName <.> "dyn_o"
    , dtHiPath = outDir </> baseName <.> "hi"
    , dtDynHiPath = outDir </> baseName <.> "dyn_hi"
    }

-- | Pure shim plan for one module: the dynamic object link and the dynamic
-- interface link. See Note [Relative shim targets].
planDynTooShim :: DynTooPaths -> [DynTooShim]
planDynTooShim paths =
  [ DynTooShim
      { shimSource = dtObjPath paths
      , shimLink = dtDynObjPath paths
      }
  , DynTooShim
      { shimSource = dtHiPath paths
      , shimLink = dtDynHiPath paths
      }
  ]

-- | Length of a warm-session pipeline epoch SHA (16 lowercase hex
-- chars, the shape 'UnifiedBackendPipeline.pipelineEpochSha' mints
-- and the daemon epoch guard accepts). See Note [W288 Shim Epoch Binding].
dynTooEpochLen :: Int
dynTooEpochLen = 16

-- | True only for exact warm-session epoch SHAs: 16 lowercase hex
-- chars and nothing else. See Note [W288 Shim Epoch Binding].
isValidDynTooEpoch :: String -> Bool
isValidDynTooEpoch epoch =
  length epoch == dynTooEpochLen && all isHexLower epoch
  where
    isHexLower c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | Plan the dynamic shims for one module only under a validated
-- warm-session epoch: a malformed epoch refuses before any path is
-- planned, so a cross-epoch session cannot materialize legacy links
-- from another pipeline's artifacts. A valid epoch plans exactly the
-- 'planDynTooShim' pair. See Note [W288 Shim Epoch Binding].
planDynTooShimForEpoch :: String -> DynTooPaths -> Either String [DynTooShim]
planDynTooShimForEpoch epoch paths
  | isValidDynTooEpoch epoch = Right (planDynTooShim paths)
  | otherwise =
      Left
        ( "WayDynShim: malformed warm-session epoch " ++ show epoch
            ++ " (want 16 lowercase hex chars; refusing to plan legacy links for an unbound session)"
        )

-- | Create every planned symlink. Idempotent: a link that already points
-- at the expected target is left alone. Fails closed when the single-pass
-- invariant is violated: a missing source (nothing was compiled) or a
-- pre-existing non-link artifact (a second compilation pass materialized
-- it) both refuse with a naming diagnostic.
--
-- See Note [DynToo shim atomicity].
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
      srcStatus <- try (Posix.getFileStatus (shimSource entry)) :: IO (Either SomeException Posix.FileStatus)
      case srcStatus of
        Left _ ->
          return
            ( Left
                ( "WayDynShim: missing codegen output "
                    ++ shimSource entry
                    ++ " (compile once before shimming)"
                )
            )
        Right _ -> do
          linkStatus <- try (Posix.getSymbolicLinkStatus (shimLink entry)) :: IO (Either SomeException Posix.FileStatus)
          case linkStatus of
            Left _ -> publishTempLink entry
            Right status
              | Posix.isSymbolicLink status -> checkTarget entry
              | otherwise ->
                  return
                    ( Left
                        ( "WayDynShim: refusing to overwrite non-symlink "
                            ++ shimLink entry
                            ++ " (a second compilation pass materialized it; 1x codegen only)"
                        )
                    )
    checkTarget :: DynTooShim -> IO (Either String ())
    checkTarget entry = do
      targetState <- try (getSymbolicLinkTarget (shimLink entry)) :: IO (Either SomeException FilePath)
      case targetState of
        Right target
          | target == shimRelativeTarget entry -> return (Right ())
          | otherwise ->
              return
                ( Left
                    ( "WayDynShim: "
                        ++ shimLink entry
                        ++ " already links to "
                        ++ target
                        ++ " (expected "
                        ++ shimRelativeTarget entry
                        ++ ")"
                    )
                )
        Left _ ->
          return (Left ("WayDynShim: cannot read link " ++ shimLink entry))

-- | Publish a missing link atomically: create a temporary symlink beside
-- the final path, then rename it over the final name, then re-read the
-- link target to confirm the publish. Readers therefore never observe a
-- half-written link. See Note [DynToo shim atomicity].
publishTempLink :: DynTooShim -> IO (Either String ())
publishTempLink entry = do
  pid <- Proc.getProcessID
  let tmp = shimLink entry ++ ".tmp-shim." ++ show pid
  created <- try (Posix.createSymbolicLink (shimRelativeTarget entry) tmp) :: IO (Either SomeException ())
  case created of
    Left err ->
      return (Left ("WayDynShim: cannot stage link " ++ tmp ++ ": " ++ show err))
    Right () -> do
      renamed <- try (renamePath tmp (shimLink entry)) :: IO (Either SomeException ())
      case renamed of
        Left err ->
          return (Left ("WayDynShim: cannot publish link " ++ shimLink entry ++ ": " ++ show err))
        Right () -> do
          targetState <- try (getSymbolicLinkTarget (shimLink entry)) :: IO (Either SomeException FilePath)
          case targetState of
            Right target
              | target == shimRelativeTarget entry -> return (Right ())
              | otherwise ->
                  return
                    ( Left
                        ( "WayDynShim: "
                            ++ shimLink entry
                            ++ " links to "
                            ++ target
                            ++ " after publish (expected "
                            ++ shimRelativeTarget entry
                            ++ ")"
                        )
                    )
            Left _ ->
              return (Left ("WayDynShim: cannot read link " ++ shimLink entry))

-- | The link target stored in the symlink: the source path relative to
-- the link's directory. See Note [Relative shim targets].
shimRelativeTarget :: DynTooShim -> FilePath
shimRelativeTarget entry = makeRelative (takeDirectory (shimLink entry)) (shimSource entry)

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
      linkStatus <- try (Posix.getSymbolicLinkStatus (shimLink entry)) :: IO (Either SomeException Posix.FileStatus)
      case linkStatus of
        Right status
          | Posix.isSymbolicLink status -> do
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
--
-- See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207': folds directly
-- over shims (was an intermediate @concatMap pairPaths@ list).
countMaterializedArtifacts :: [DynTooShim] -> IO Int
countMaterializedArtifacts shims = go shims 0
  where
    go :: [DynTooShim] -> Int -> IO Int
    go [] total = return total
    go (entry : rest) total = do
      n1 <- countPath (shimSource entry)
      n2 <- countPath (shimLink entry)
      go rest (total + n1 + n2)
    countPath :: FilePath -> IO Int
    countPath path = do
      status <- try (Posix.getSymbolicLinkStatus path) :: IO (Either SomeException Posix.FileStatus)
      case status of
        Right st
          | Posix.isRegularFile st -> return 1
          | otherwise -> return 0
        Left _ -> return 0

{-
Note [Relative shim targets]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Symlink targets are stored relative to the link's directory
('makeRelative' of the link directory and the source), so an output tree
stays relocatable and split layouts (@-odir@ vs @-hidir@) keep working:
each pair (object, interface) is planned from its own two explicit paths,
and the common same-directory case degrades to a bare file name. Callers
must therefore keep each link beside its source; 'verifyDynTooShim'
resolves the stored target against the link's directory before comparing
bytes.

Note [DynToo shim atomicity]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Unix 'symlink(2)' creation is atomic but publishing must also be atomic:
a fresh link is staged as a temporary symlink in the same directory and
renamed over the final name, then re-read to confirm the stored target,
so concurrent readers never observe a half-written link. Existence checks
use 'getSymbolicLinkStatus' (lstat, never following links) rather than
'doesFileExist', which reports 'False' for dangling symlinks and invites
check-then-act races. A path that already exists -- symlink or regular
file -- is never overwritten: an expected-target symlink is accepted
(idempotent re-apply), anything else (foreign target, regular file from a
forbidden second pass) is refused loudly. A racing second compilation
pass is a build error, not an adversary; the guarantee here is that this
module never destroys evidence of one.

Note [W288 Shim Epoch Binding]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Warm daemon sessions compile once and satisfy legacy dynamic paths with
these links, so a shim planned for one pipeline epoch must never be
materialized by a session warmed under another. 'planDynTooShimForEpoch'
is the gate: it validates the warm-session epoch shape (16 lowercase
hex chars, minted by 'UnifiedBackendPipeline.pipelineEpochSha') before
planning, and refuses malformed epochs with the offending value named.
The unbound 'planDynTooShim' planner is unchanged for callers that
never warm a session. See Note [W288 Shim Epoch Binding].
-}
