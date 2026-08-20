{-# LANGUAGE LambdaCase #-}
module Main where
import Distribution.Simple.Program
import Distribution.Verbosity
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)

-- Verbatim control flow from libraries/ghc-boot/Setup.hs confHook
-- (lookupEnv GIT_COMMIT_ID, else requireProgram git + rev-parse HEAD).
main :: IO ()
main = do
  gitCommitId <- lookupEnv "GIT_COMMIT_ID" >>= \case
    Just str -> return ("from-env:" ++ str)
    Nothing -> do
      (git, _progdb) <- requireProgram normal (simpleProgram "git") defaultProgramDb
      out <- getProgramOutput normal git ["rev-parse", "HEAD"]
      return ("from-git:" ++ out)
  putStrLn gitCommitId
