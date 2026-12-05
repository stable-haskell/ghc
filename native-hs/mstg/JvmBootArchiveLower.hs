-- SPDX-License-Identifier: Apache-2.0
-- | Whole-archive @MSTG 3.0 -> ClassFile v69@ lowering: every
-- boot-archive module compiles through the joint global table into
-- one deterministic @GhcJvmPure.Boot.jar@ with zero refusals and
-- zero subprocess calls at compile time ('INV-COMP-006').
module JvmBootArchiveLower
  ( BootCompileStats (..)
  , compileBootArchiveToJar
  , compileBootArchiveToJarOpt
  , compileBootDocsToJar
  , compileBootDocsToJarOpt
  ) where

import qualified Data.ByteString as BS
import Jstg.Ast (AstDoc)
import MstgAst (MstgModule, jvm25Profile)
import MstgBridge (toJstgDoc)
import MstgOpt (MstgOptEnv, defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgToJvmClass
  ( BootArchiveStats (..)
  , bootVerifierClass
  , compileBootArchive
  , jvmClassesToJar
  )

-- | Boot-archive compile statistics: module, binding, class, and jar
-- byte counts plus refusal counters (always zero on success).
data BootCompileStats = BootCompileStats
  { bcsModules :: Int
  , bcsBindings :: Int
  , bcsClasses :: Int
  , bcsBytes :: Int
  , bcsRefusedModules :: Int
  , bcsRefusedBindings :: Int
  } deriving (Eq, Show)

-- | Compile boot-archive modules with no optimization passes to a
-- deterministic standalone @GhcJvmPure.Boot.jar@.
compileBootArchiveToJar :: [MstgModule] -> Either String (BS.ByteString, BootCompileStats)
compileBootArchiveToJar modules = do
  docs <- mapM toJstgDoc modules
  compileBootDocsToJar docs

-- | Shared optimizer environment for the boot-archive pipeline.
-- The old version rebuilt the profile and environment per module
-- (once per 'runPipeline' call); one shared value is identical and
-- avoids the per-module allocation.
bootOptEnv :: MstgOptEnv
bootOptEnv = defaultOptEnv jvm25Profile

-- | Compile boot-archive modules through the @--opt-mstg@ 6-pass
-- pipeline to a deterministic standalone @GhcJvmPure.Boot.jar@.
compileBootArchiveToJarOpt :: [MstgModule] -> Either String (BS.ByteString, BootCompileStats)
compileBootArchiveToJarOpt modules = do
  optModules <- mapM (runPipeline defaultPipeline) modules
  docs <- mapM toJstgDoc optModules
  compileBootDocsToJar docs
  where
    runPipeline passes mm = case runMstgPipeline bootOptEnv passes mm of
      Right opt -> Right opt
      Left errs -> Left ("mstg: optimization failed: " ++ show errs)

-- | Pack lowered documents (plus the pure-Haskell @BootVerifier@) as
-- a deterministic standalone jar.
compileBootDocsToJar :: [AstDoc] -> Either String (BS.ByteString, BootCompileStats)
compileBootDocsToJar docs = do
  (classes, stats) <- compileBootArchive docs
  (verifierName, verifierBytes) <- bootVerifierClass
  jar <- jvmClassesToJar ((verifierName, verifierBytes) : classes)
  Right (jar, toStats jar stats)

-- | Pack optimized-lowered documents: identical to
-- 'compileBootDocsToJar' (the caller optimizes first).
compileBootDocsToJarOpt :: [AstDoc] -> Either String (BS.ByteString, BootCompileStats)
compileBootDocsToJarOpt = compileBootDocsToJar

-- | Lift archive statistics with the jar byte count.
toStats :: BS.ByteString -> BootArchiveStats -> BootCompileStats
toStats jar stats = BootCompileStats
  { bcsModules = basModules stats
  , bcsBindings = basBindings stats
  , bcsClasses = basClasses stats
  , bcsBytes = BS.length jar
  , bcsRefusedModules = basRefusedModules stats
  , bcsRefusedBindings = basRefusedBindings stats
  }
