-- SPDX-License-Identifier: Apache-2.0
-- | Whole-archive @MSTG 3.0 -> ClassFile v69@ lowering: every
-- boot-archive module compiles through the joint global table into
-- one deterministic @GhcJvmPure.Boot.jar@ with zero refusals and
-- zero subprocess calls at compile time ('INV-COMP-006').
module JvmBootArchiveLower
  ( BootCompileStats (..)
  , compileBootArchiveToJar
  , compileBootArchiveToJarOpt
  , compileBootArchiveToExecutableJar
  , compileBootDocsToJar
  , compileBootDocsToJarOpt
  , compileBootDocsToExecutableJar
  , jarEpochHex
  , verifyJarEpoch
  , compileBootArchiveToJarEpoch
  , compileBootArchiveToExecutableJarEpoch
  ) where

import Data.List (sortOn)
import qualified Data.ByteString as BS
import JarWriter (writeJar)
import Jstg.Ast (AstDoc)
import JvmEmitVerify (verifyEmittedClasses)
import MstgAst (MstgModule, jvm25Profile)
import MstgBridge (toJstgDoc)
import MstgOpt (MstgOptEnv, defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgToJvmClass
  ( BootArchiveStats (..)
  , bootVerifierClass
  , compileBootArchive
  , jvmClassesToJar
  )
import PkgCasHash (sha256, toHexLower)

-- | Boot-archive compile statistics: module, binding, class, and jar
-- byte counts plus refusal counters (always zero on success).
data BootCompileStats = BootCompileStats
  { bcsModules :: Int
  , bcsBindings :: Int
  , bcsClasses :: Int
  , bcsBytes :: Int
  , bcsRefusedModules :: Int
  , bcsRefusedBindings :: Int
  , bcsEpoch :: String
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

-- | Compile boot-archive modules to a deterministic standalone
-- @GhcJvmPure.Boot.jar@ whose manifest names the pure-Haskell
-- @BootVerifier@ as @Main-Class@: @java -jar <boot.jar> <boot.jar>@
-- loads and links every entry under HotSpot verification
-- (@-Xverify:all@ is the test-time second leg; see
-- 'JvmBootVerifyCheck'). Same emission gate as the library jar.
compileBootArchiveToExecutableJar :: [MstgModule] -> Either String (BS.ByteString, BootCompileStats)
compileBootArchiveToExecutableJar modules = do
  docs <- mapM toJstgDoc modules
  compileBootDocsToExecutableJar docs

-- | Pack lowered documents (plus the pure-Haskell @BootVerifier@)
-- as a deterministic standalone jar. Every class (verifier
-- included) clears the 'JvmEmitVerify' emission gate before any
-- jar byte is written, so a corrupt class fails closed here
-- instead of at HotSpot load; entry order is ascending path.
compileBootDocsToJar :: [AstDoc] -> Either String (BS.ByteString, BootCompileStats)
compileBootDocsToJar = packBootDocs False

-- | 'compileBootDocsToJar' with @Main-Class: bridge.rt.BootVerifier@
-- so the archive is directly runnable as an executable jar.
compileBootDocsToExecutableJar :: [AstDoc] -> Either String (BS.ByteString, BootCompileStats)
compileBootDocsToExecutableJar = packBootDocs True

packBootDocs :: Bool -> [AstDoc] -> Either String (BS.ByteString, BootCompileStats)
packBootDocs executable docs
  | null docs =
      Left "boot-archive: empty module set (no documents to compile)"
  | otherwise = do
      (classes, stats) <- compileBootArchive docs
      (verifierName, verifierBytes) <- bootVerifierClass
      let allClasses = (verifierName, verifierBytes) : classes
          entries = [(name ++ ".class", bytes) | (name, bytes) <- sortOn fst allClasses]
          dotName = map (\c -> if c == '/' then '.' else c) verifierName
      checkBootClassSet verifierName classes
      _ <- verifyEmittedClasses verifierName allClasses
      jar <- case executable of
        False -> jvmClassesToJar allClasses
        True -> writeJar (Just dotName) entries
      Right (jar, toStats jar stats)

-- | Boot-set shape gate before the shared emission gate (see
-- Note [W293 Boot Archive Non-Empty Set]): a lowered archive must
-- carry at least one module class, and no module class may claim
-- the verifier's own binary name (the spliced verifier would
-- shadow it, or be shadowed, in the jar). Duplicate module classes
-- are refused downstream by 'verifyEmittedClasses' (see
-- Note [W293 Exact Class-Set Shape] in 'JvmEmitVerify').
checkBootClassSet :: String -> [(String, BS.ByteString)] -> Either String ()
checkBootClassSet verifierName classes
  | null classes =
      Left "boot-archive: empty class set (no module classes lowered)"
  | verifierName `elem` map fst classes =
      Left ("boot-archive: module class collides with verifier " ++ verifierName)
  | otherwise = Right ()

-- | Pack optimized-lowered documents: identical to
-- 'compileBootDocsToJar' (the caller optimizes first).
compileBootDocsToJarOpt :: [AstDoc] -> Either String (BS.ByteString, BootCompileStats)
compileBootDocsToJarOpt = compileBootDocsToJar

-- | Lift archive statistics with the jar byte count and epoch.
toStats :: BS.ByteString -> BootArchiveStats -> BootCompileStats
toStats jar stats = BootCompileStats
  { bcsModules = basModules stats
  , bcsBindings = basBindings stats
  , bcsClasses = basClasses stats
  , bcsBytes = BS.length jar
  , bcsRefusedModules = basRefusedModules stats
  , bcsRefusedBindings = basRefusedBindings stats
  , bcsEpoch = jarEpochHex jar
  }

-- ------------------------------------------------------------ jar epoch

-- | Deterministic jar epoch: SHA-256 of the canonical jar bytes,
-- 64 lowercase hex characters. Because 'packBootDocs' output is
-- byte-canonical (sorted entries, fixed stamp), identical inputs
-- always yield the same epoch and any drift changes it.
jarEpochHex :: BS.ByteString -> String
jarEpochHex jar = toHexLower (sha256 jar)

-- | Strict epoch shape: exactly 64 lowercase hex characters.
isEpochHex :: String -> Bool
isEpochHex s = length s == 64 && all isHexLowerChar s
  where
    isHexLowerChar c = ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')

-- | Verify jar bytes against an expected epoch: malformed
-- epochs and mismatches refuse naming expected and computed
-- digests; no jar bytes escape on refusal.
verifyJarEpoch :: String -> BS.ByteString -> Either String String
verifyJarEpoch expected jar
  | not (isEpochHex expected) =
      Left "boot-archive: malformed jar epoch (expected 64 lowercase hex)"
  | otherwise = case jarEpochHex jar of
      actual
        | actual == expected -> Right actual
        | otherwise -> Left ("boot-archive: jar epoch mismatch (expected "
            ++ expected ++ ", computed " ++ actual ++ ")")

-- | Epoch-verified library jar: compile deterministically, then
-- refuse (no bytes) unless the jar epoch equals @expectedEpoch@
-- exactly. See Note [W287 Boot Archive Jar Epoch].
compileBootArchiveToJarEpoch :: String -> [MstgModule] -> Either String (BS.ByteString, BootCompileStats)
compileBootArchiveToJarEpoch expected modules = do
  (jar, stats) <- compileBootArchiveToJar modules
  _ <- verifyJarEpoch expected jar
  Right (jar, stats)

-- | Epoch-verified executable jar: same strict gate as
-- 'compileBootArchiveToJarEpoch' over the @Main-Class@ jar.
-- See Note [W287 Boot Archive Jar Epoch].
compileBootArchiveToExecutableJarEpoch :: String -> [MstgModule] -> Either String (BS.ByteString, BootCompileStats)
compileBootArchiveToExecutableJarEpoch expected modules = do
  (jar, stats) <- compileBootArchiveToExecutableJar modules
  _ <- verifyJarEpoch expected jar
  Right (jar, stats)

{-
Note [W293 Boot Archive Non-Empty Set]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'packBootDocs' refuses an empty document list and an empty lowered
class set before any jar byte is written: previously an empty
archive silently produced a jar carrying only the spliced runtime
and verifier classes, statted as a zero-module success. A boot
archive with no modules is a caller error, not a valid epoch
input. The verifier-collision guard in 'checkBootClassSet' keeps
a module class from ever shadowing (or being shadowed by) the
spliced @bridge\/rt\/BootVerifier@ entry.
See Note [W293 Boot Archive Non-Empty Set].
-}

{-
Note [W287 Boot Archive Jar Epoch]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
'jarEpochHex' pins a boot-archive build by the SHA-256 of its
canonical jar bytes (sorted entries, fixed 1980 stamp, verifier
emission gate), reported as 'bcsEpoch' on every compile. The
epoch wrappers verify a caller-pinned epoch strictly before
returning any bytes: malformed shapes (anything but 64 lowercase
hex) and mismatches refuse deterministically, so an archive built
from a drifted module set or a stale cache entry can never pass
as the live boot epoch (INV-COMP-008). Determinism is the
enabling property: repeated builds are byte-identical, so the
epoch is stable across runs and sensitive to any input drift.
-}
