-- SPDX-License-Identifier: Apache-2.0
-- | Executable entry for the CLR resumable-IR driver
-- (@clr-unknown-net10-ghc --from-mstg=IN.bmstg --emit-dll=OUT.dll@);
-- all resume logic lives in "ClrFromMstg".
--
-- Note [Clr Bmstg Pipe Door]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pipe spelling @ghc --from-bmstg[=IN] --target=clr@ is
-- normalised here, in the executable entry only, onto the checked
-- @--from-mstg@ door: @--from-bmstg@ expands to @-x bmstg
-- --from-mstg@, so the input path (or @-@ \/ bare stdin) must carry
-- @BMSTG@ magic and every corrupt frame refuses before any output
-- is touched. @--target=clr@ (or @--target clr@) is consumed as the
-- one supported target; any other target refuses fail-closed with
-- exit @2@. An output of @-@ (@-o -@ \/ @--emit-dll=-@) writes the
-- deterministic PE bytes to stdout instead of a file literally
-- named @-@. All other spellings delegate unchanged to
-- 'clrFromMstgMain'. See Note [Clr From-Mstg Resume] in
-- "ClrFromMstg".
module ClrFromMstgMain (main) where

import qualified Data.ByteString as BS
import Control.Exception (SomeException, evaluate, try)
import Data.List (isPrefixOf)
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)
import ClrCompilerMain (ClrOptions (..), parseClrArgs)
import ClrFromMstg (clrFromMstgMain, resumableDllFromBytes, resolveClrIrFormat)

-- | Normalise the pipe-door spellings (See Note [Clr Bmstg Pipe
-- Door]); a refusal is a 'Left' naming the bad flag.
normalizePipeArgs :: [String] -> Either String [String]
normalizePipeArgs [] = Right []
normalizePipeArgs (a : rest)
  | a == "--from-bmstg" = fmap (["-x", "bmstg", "--from-mstg"] ++) (normalizePipeArgs rest)
  | "--from-bmstg=" `isPrefixOf` a =
      let val = drop (length "--from-bmstg=") a
      in if null val
           then Left "clr --from-bmstg: empty argument to --from-bmstg"
           else fmap (["-x", "bmstg", "--from-mstg=" ++ val] ++) (normalizePipeArgs rest)
  | a == "--target" = case rest of
      (val : more)
        | val == "clr" -> normalizePipeArgs more
        | otherwise -> Left ("clr --target: refusing target " ++ val ++ " (want clr)")
      [] -> Left "clr --target: missing argument to --target (want clr)"
  | "--target=" `isPrefixOf` a =
      let val = drop (length "--target=") a
      in if val == "clr"
           then normalizePipeArgs rest
           else Left ("clr --target: refusing target " ++ val ++ " (want clr)")
  | otherwise = (a :) <$> normalizePipeArgs rest

-- | The stdin input when the normalised options ask for a @-@
-- output file (stdout PE), mirroring the pending @-x@ rule of
-- "ClrFromMstg" ('runClrFromMstg' is not exported with its format
-- resolution, so the pipe door re-derives it identically).
stdoutInput :: String -> [String] -> Maybe (ClrOptions, FilePath)
stdoutInput prog args = case parseClrArgs prog args of
  Right opts
    | wantsStdout opts -> (opts,) <$> optFromMstg opts
  _ -> Nothing
  where
    wantsStdout :: ClrOptions -> Bool
    wantsStdout opts = optEmitDll opts == Just "-" || optOut opts == Just "-"

-- | Emit the deterministic PE for the pipe input to stdout; any
-- refusal is exit @2@ with nothing written to stdout.
runStdoutPipe :: ClrOptions -> FilePath -> IO Int
runStdoutPipe opts input = do
  let overrides = [(input, lang) | Just lang <- [optXPending opts]] ++ optXOverrides opts
  case resolveClrIrFormat overrides input of
    Left why -> fail2 why
    Right format -> do
      -- Force the (lazy) pipe bytes to EOF inside the 'try': a
      -- truncated stdin pipe then refuses here as exit 2 with no
      -- stdout, instead of escaping as a lazy-IO exception mid-decode.
      bytesE <- try (do
                      bs <- if input == "-" then BS.getContents else BS.readFile input
                      _ <- evaluate (BS.length bs)
                      pure bs)
        :: IO (Either SomeException BS.ByteString)
      case bytesE of
        Left err -> fail2 ("clr --from-bmstg: cannot read " ++ input ++ ": " ++ show err)
        Right bytes -> do
          resumedE <- try (resumableDllFromBytes format bytes)
            :: IO (Either SomeException (Either String BS.ByteString))
          case resumedE of
            Left err -> fail2 ("clr --from-bmstg: corrupt bmstg input " ++ input ++ ": " ++ show err)
            Right (Left why) -> fail2 why
            Right (Right dll) -> do
              _ <- evaluate (BS.length dll)
              BS.putStr dll
              pure 0

fail2 :: String -> IO Int
fail2 msg = hPutStrLn stderr msg >> pure 2

main :: IO ()
main = do
  args <- getArgs
  prog <- getProgName
  case normalizePipeArgs args of
    Left why -> hPutStrLn stderr why >> exitWith (ExitFailure 2)
    Right norm -> do
      code <- case stdoutInput prog norm of
        Just (opts, input) -> runStdoutPipe opts input
        Nothing -> clrFromMstgMain norm
      exitWith (if code == 0 then ExitSuccess else ExitFailure code)
