-- SPDX-License-Identifier: Apache-2.0
-- | Pure in-process multi-module boot linker for the JVM target
-- (w267-06): compiles real multi-module Haskell programs
-- (@Main.hs@ importing a local ADT\/closure @Lib.hs@) through
-- @StgToMstg -> MstgOpt -> MstgToJvmClass@ and links them to one
-- self-contained runnable @.jar@, entirely inside the running
-- Haskell process. No Java compiler subprocess and no external
-- compiler, @java@, @javac@, or @jar@ tool runs at link time
-- ('INV-COMP-006'); the only toolchain call is the pinned GHC 9.14
-- library driven in-process by 'compileHsToMstg' ('INV-COMP-001').
--
-- The link is strict ('linkCompiledJarStrict'): an empty or
-- duplicate module set, a home import absent from the set (an
-- unlinked external module), or an entry naming no top-level binder
-- refuses deterministically with no jar bytes, rather than emitting
-- a jar that stubs the missing module and misbehaves at run time.
-- Multi-constructor ADTs (recursive @Tree@, @Maybe@, lists),
-- local closures and partial applications, and @Int#@\/@Word#@
-- arithmetic ride the shared pipeline: 'mergeForLink' unboxes the
-- @Int@ entry and nullary tops, @MstgToJvmClass@ lowers tags, @Pap@
-- nodes and primop lanes to verified @ClassFile v69@ bytes, and the
-- JVM leg packs and re-verifies the jar before any byte leaves.
module PureJvmBootLinker
  ( LinkSpec (..)
  , defaultLinkSpec
  , LinkStats (..)
  , linkModulesJar
  , compileLinkJar
  , nonClosedReason
  ) where

import qualified Data.ByteString as BS
import Data.List (intercalate, nub, sort)
import InTreeMstgPipeline
  ( CompiledModule (..)
  , InTreeConfig
  , compileHsToMstg
  , linkCompiledJarStrict
  )

-- | Link configuration: the strict entry binder name and whether
-- the merged unit must pass the MSTG lint at link time.
data LinkSpec = LinkSpec
  { lsEntry :: String
  , lsLint :: Bool
  } deriving (Eq, Show)

-- | Default spec: strict entry, no link lint (the per-module lint
-- already ran inside 'compileHsToMstg' when configured there).
defaultLinkSpec :: String -> LinkSpec
defaultLinkSpec entry = LinkSpec {lsEntry = entry, lsLint = False}

-- | What one successful link joined: module count plus the stable,
-- sorted module names, so receipts are deterministic.
data LinkStats = LinkStats
  { lsModules :: Int
  , lsModuleNames :: [String]
  , lstEntry :: String
  } deriving (Eq, Show)

-- | Refuse a module set that cannot link closed, before any
-- lowering: empty, duplicate-named, or importing a home module that
-- is not in the set. The import check itself lives in
-- 'linkCompiledJarStrict'; this preflight only names the failure
-- class deterministically for callers that link pre-compiled units.
nonClosedReason :: [CompiledModule] -> Maybe String
nonClosedReason [] = Just "pure-link: no input modules"
nonClosedReason mods
  | not (null dupes) =
      Just ("pure-link: duplicate module(s): " ++ intercalate ", " dupes)
  | not (null missing) =
      Just ("pure-link: unlinked external module(s): " ++ intercalate ", " missing)
  | otherwise = Nothing
  where
    names = map cmName mods
    dupes = [n | n <- nub names, length (filter (== n) names) > 1]
    missing = nub [imp | m <- mods, (imp, _) <- cmImports m, imp `notElem` names]

-- | Link already-compiled modules to verified runnable jar bytes.
-- The entry must name a top-level binder of the merged unit and
-- every recorded home import must be present in the set; both
-- failures are deterministic refusals with no bytes returned.
linkModulesJar :: LinkSpec -> [CompiledModule] -> Either String (BS.ByteString, LinkStats)
linkModulesJar spec mods = case nonClosedReason mods of
  Just why -> Left why
  Nothing -> do
    jar <- linkCompiledJarStrict (lsLint spec) (lsEntry spec) mods
    Right (jar, LinkStats (length mods) (sort (map cmName mods)) (lsEntry spec))

-- | Compile real @.hs@ sources in-process ('compileHsToMstg') and
-- link them with 'linkModulesJar': the one-call path from
-- multi-module Haskell source to a standalone runnable @.jar@.
compileLinkJar :: InTreeConfig -> [FilePath] -> LinkSpec
               -> IO (Either String (BS.ByteString, LinkStats))
compileLinkJar cfg files spec = do
  compiled <- compileHsToMstg cfg files
  pure (compiled >>= linkModulesJar spec)
