-- SPDX-License-Identifier: Apache-2.0
-- | Live Java 25 verification for the boot-archive jar: the
-- pure-Haskell @BootVerifier@ class (emitted by 'bootVerifierClass',
-- so no @javac@ is involved) runs on Temurin 25 with explicit
-- @-Xverify:all@ bytecode verification enabled and loads plus links
-- every @.class@ entry. This module only shells out to @java@ at
-- *test* time; compilation itself never spawns a subprocess
-- ('INV-COMP-006'), and verification is never weakened
-- ('-Xverify:none' is forbidden).
--
-- Note [Strict Boot-Verify counters]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The @BootVerifier@ prints @BOOT-VERIFY ok=\<n\>@ and
-- @BOOT-VERIFY fail=\<m\>@ counters (one @println(int)@ each, so the
-- honest suffix is a bare decimal plus a newline). 'parseVerifyOutput'
-- used to accept any 'reads' suffix (@[(n, _)]@), so a truncated or
-- concatenated counter such as @ok=12xyz@ parsed as @12@ and a
-- negative counter such as @ok=-3@ parsed as @-3@. Both are corrupt
-- verifier output and now fail closed: the remainder past the digits
-- must be blank and the count must be non-negative. Likewise
-- 'verifyBootJar' used to rely on the JVM default verifier and passed
-- no explicit flag; it now pins @-Xverify:all@ so HotSpot verifies
-- every loaded class exactly like the @jvm\/compiler@ lane's
-- @Loader.check@ strict-verification gate. The pinned flags live in
-- 'UnifiedBackendPipeline' ('strictVerifyFlags'), not in a string
-- literal here, so the gate has one source of truth.
-- See Note [Unified Backend Pipeline Binding] in UnifiedBackendPipeline.
module JvmBootVerifyCheck
  ( VerifyReport (..)
  , verifyBootJar
  , parseVerifyOutput
  ) where

import Data.Char (isSpace)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import UnifiedBackendPipeline (strictVerifyFlags)

-- | Outcome of one boot-jar verification run.
data VerifyReport = VerifyReport
  { vrJar :: FilePath
  , vrLoaded :: Int
  , vrFailed :: Int
  , vrErrors :: [String]
  } deriving (Eq, Show)

-- | Run @java -Xverify:all -cp <jar> bridge.rt.BootVerifier <jar>@ on
-- Temurin 25 and parse the @BOOT-VERIFY@ counters. The JVM verifies
-- every loaded class (See Note [Strict Boot-Verify counters]); any
-- nonzero exit or unparseable output fails.
verifyBootJar :: FilePath -> FilePath -> IO (Either String VerifyReport)
verifyBootJar java jar = do
  (code, out, err) <- readProcessWithExitCode java (strictVerifyFlags ++ ["-cp", jar, "bridge.rt.BootVerifier", jar]) ""
  case (code, parseVerifyOutput jar out) of
    (ExitSuccess, Right (loaded, failed))
      | failed == 0 -> return (Right (VerifyReport jar loaded failed []))
      | otherwise -> return (Left ("boot-verify: " ++ show failed ++ " class failures in " ++ jar ++ "\n" ++ out ++ "\n" ++ err))
    (ExitSuccess, Left why) -> return (Left ("boot-verify: unparseable output for " ++ jar ++ ": " ++ why ++ "\n" ++ out ++ "\n" ++ err))
    (ExitFailure n, _) -> return (Left ("boot-verify: java exit " ++ show n ++ " for " ++ jar ++ "\n" ++ out ++ "\n" ++ err))

-- | Parse @BOOT-VERIFY ok=@\/@fail=@ counter lines: the suffix past
-- the prefix must be a bare non-negative decimal with only blank
-- remainder, else 'Nothing' (See Note [Strict Boot-Verify counters]).
parseVerifyOutput :: FilePath -> String -> Either String (Int, Int)
parseVerifyOutput jar out = case (findNum "BOOT-VERIFY ok=", findNum "BOOT-VERIFY fail=") of
  (Just loaded, Just failed) -> Right (loaded, failed)
  _other -> Left ("missing BOOT-VERIFY counters in output for " ++ jar)
  where
    findNum prefix = case [line | line <- lines out, prefix `isPrefixOf` line] of
      (line : _) -> case reads (drop (length prefix) line) :: [(Int, String)] of
        [(n, rest)] | n >= 0 && all isSpace rest -> Just n
        _otherRead -> Nothing
      _otherLine -> Nothing
    isPrefixOf prefix text = take (length prefix) text == prefix
