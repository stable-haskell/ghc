-- SPDX-License-Identifier: Apache-2.0
-- | Live Java 25 verification for the boot-archive jar: the
-- pure-Haskell @BootVerifier@ class (emitted by 'bootVerifierClass',
-- so no @javac@ is involved) runs on Temurin 25 with default strict
-- bytecode verification enabled and loads plus links every @.class@
-- entry. This module only shells out to @java@ at *test* time;
-- compilation itself never spawns a subprocess ('INV-COMP-006'), and
-- verification is never weakened ('-Xverify:none' is forbidden).
module JvmBootVerifyCheck
  ( VerifyReport (..)
  , verifyBootJar
  , parseVerifyOutput
  ) where

import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

-- | Outcome of one boot-jar verification run.
data VerifyReport = VerifyReport
  { vrJar :: FilePath
  , vrLoaded :: Int
  , vrFailed :: Int
  , vrErrors :: [String]
  } deriving (Eq, Show)

-- | Run @java -cp <jar> bridge.rt.BootVerifier <jar>@ on Temurin 25
-- and parse the @BOOT-VERIFY@ counters. The JVM runs with default
-- strict verification; any nonzero exit or unparseable output fails.
verifyBootJar :: FilePath -> FilePath -> IO (Either String VerifyReport)
verifyBootJar java jar = do
  (code, out, err) <- readProcessWithExitCode java ["-cp", jar, "bridge.rt.BootVerifier", jar] ""
  case (code, parseVerifyOutput jar out) of
    (ExitSuccess, Right (loaded, failed))
      | failed == 0 -> return (Right (VerifyReport jar loaded failed []))
      | otherwise -> return (Left ("boot-verify: " ++ show failed ++ " class failures in " ++ jar ++ "\n" ++ out ++ "\n" ++ err))
    (ExitSuccess, Left why) -> return (Left ("boot-verify: unparseable output for " ++ jar ++ ": " ++ why ++ "\n" ++ out ++ "\n" ++ err))
    (ExitFailure n, _) -> return (Left ("boot-verify: java exit " ++ show n ++ " for " ++ jar ++ "\n" ++ out ++ "\n" ++ err))

-- | Parse @BOOT-VERIFY ok=@\/@fail=@ counter lines.
parseVerifyOutput :: FilePath -> String -> Either String (Int, Int)
parseVerifyOutput jar out = case (findNum "BOOT-VERIFY ok=", findNum "BOOT-VERIFY fail=") of
  (Just loaded, Just failed) -> Right (loaded, failed)
  _ -> Left ("missing BOOT-VERIFY counters in output for " ++ jar)
  where
    findNum prefix = case [line | line <- lines out, prefix `isPrefixOf` line] of
      (line : _) -> case reads (drop (length prefix) line) :: [(Int, String)] of
        [(n, _)] -> Just n
        _ -> Nothing
      _ -> Nothing
    isPrefixOf prefix text = take (length prefix) text == prefix
