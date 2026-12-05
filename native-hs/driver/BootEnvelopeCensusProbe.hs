-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Bounded diagnostic census for one caller-owned producer document.
--
-- This reports parser counters only. It is not a schema validator or an
-- admission decision. The caller remains responsible for binding and
-- protecting the input path and for choosing an affordable byte cap.
--
-- BootEnvelopeCensusProbe [--timings] DOCUMENT
-- Build with the existing BoundedInput module and BootEnvelopeCensus.hs.
module Main (main) where

-- Note [B3 Prune Diag Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- The census output block chained one @(++)@ intermediate per row and
-- 'forceString' folded with a lazy right fold over the input spine.
-- The B3 shape renders each row through a single 'ShowS'
-- difference-list composition and forces input text with an explicit
-- strict left walk, so each row materializes once and each input
-- character is forced exactly once in constant extra space. Same
-- bytes, same counters.
import BootEnvelopeCensus
  ( Census (..), CensusFailure (..), CensusLimits (..), census )
import BoundedInput (BoundedInput (..), readBoundedInput)
import Control.Exception (evaluate)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

documentCap :: Integer
documentCap = 64 * 1024 * 1024

main :: IO ()
main = do
  args <- getArgs
  case args of
    [path] -> probe False path
    ["--timings", path] -> probe True path
    _ -> hPutStrLn stderr "usage: BootEnvelopeCensusProbe [--timings] DOCUMENT"
      >> exitFailure

probe :: Bool -> FilePath -> IO ()
probe timings path = do
  input <- timed timings "document_read_utf8_force_text" forceInput
    (readBoundedInput documentCap path) >>= requireInput
  let budget = limits (toInteger (byteCount input))
  result <- timed timings "boot_envelope_census_force_counters" forceResult
    (pure (census budget (decodedText input)))
  putStrLn (showString "document_bytes " . shows (byteCount input) $ "")
  case result of
    Left failure -> do
      putStrLn (showString "census_refusal " . shows failure $ "")
      exitFailure
    Right counts -> do
      putStrLn (showString "raw_characters " . shows (cRawCharacters counts) $ "")
      putStrLn (showString "tokens " . shows (cTokens counts) $ "")
      putStrLn (showString "value_nodes " . shows (cValueNodes counts) $ "")
      putStrLn (showString "object_keys " . shows (cObjectKeys counts) $ "")
      putStrLn (showString "max_container_depth " . shows (cMaxContainerDepth counts) $ "")
      putStrLn (showString "max_container_width " . shows (cMaxContainerWidth counts) $ "")
      putStrLn (showString "max_key_characters " . shows (cMaxKeyCharacters counts) $ "")
      putStrLn (showString "total_key_characters " . shows (cTotalKeyCharacters counts) $ "")
      putStrLn (showString "max_value_string_characters " . shows (cMaxValueStringCharacters counts) $ "")
      putStrLn (showString "total_value_string_characters " . shows (cTotalValueStringCharacters counts) $ "")

limits :: Integer -> CensusLimits
limits value = CensusLimits
  { clRawCharacters = value
  , clTokens = value
  , clValueNodes = value
  , clContainerDepth = value
  , clContainerWidth = value
  , clDecodedStringCharacters = value
  , clTotalDecodedCharacters = value
  }

requireInput :: Show err => Either err BoundedInput -> IO BoundedInput
requireInput (Left failure) = hPutStrLn stderr (show failure) >> exitFailure
requireInput (Right input) = pure input

timed :: Bool -> String -> (value -> ()) -> IO value -> IO value
timed False _ force action = do
  value <- action
  _ <- evaluate (force value)
  pure value
timed True label force action = do
  start <- getMonotonicTimeNSec
  value <- action
  _ <- evaluate (force value)
  end <- getMonotonicTimeNSec
  putStrLn (showString "phase_ns " . showString label . showString " " . shows (end - start) $ "")
  pure value

forceInput :: Either err BoundedInput -> ()
forceInput (Left _) = ()
forceInput (Right input) =
  byteCount input `seq` forceString (decodedText input)

forceResult :: Either CensusFailure Census -> ()
forceResult (Left (InvalidLimit name)) = forceString name
forceResult (Left (SyntaxFailure offset message)) =
  offset `seq` forceString message
forceResult (Left (LimitFailure name observed bound)) =
  forceString name `seq` observed `seq` bound `seq` ()
forceResult (Right counts) =
     cRawCharacters counts `seq` cTokens counts `seq`
     cValueNodes counts `seq` cObjectKeys counts `seq`
     cMaxContainerDepth counts `seq` cMaxContainerWidth counts `seq`
     cMaxKeyCharacters counts `seq` cTotalKeyCharacters counts `seq`
     cMaxValueStringCharacters counts `seq`
     cTotalValueStringCharacters counts `seq` ()

-- Strict single-pass spine walk: each character forced once, no
-- intermediate list. See Note [B3 Prune Diag Perf].
forceString :: String -> ()
forceString = go
  where
    go [] = ()
    go (character : rest) = character `seq` go rest
