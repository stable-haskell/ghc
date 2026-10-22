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
  putStrLn ("document_bytes " ++ show (byteCount input))
  case result of
    Left failure -> do
      putStrLn ("census_refusal " ++ show failure)
      exitFailure
    Right counts -> do
      putStrLn ("raw_characters " ++ show (cRawCharacters counts))
      putStrLn ("tokens " ++ show (cTokens counts))
      putStrLn ("value_nodes " ++ show (cValueNodes counts))
      putStrLn ("object_keys " ++ show (cObjectKeys counts))
      putStrLn ("max_container_depth " ++ show (cMaxContainerDepth counts))
      putStrLn ("max_container_width " ++ show (cMaxContainerWidth counts))
      putStrLn ("max_key_characters " ++ show (cMaxKeyCharacters counts))
      putStrLn ("total_key_characters " ++ show (cTotalKeyCharacters counts))
      putStrLn ("max_value_string_characters " ++ show (cMaxValueStringCharacters counts))
      putStrLn ("total_value_string_characters " ++ show (cTotalValueStringCharacters counts))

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
  putStrLn ("phase_ns " ++ label ++ " " ++ show (end - start))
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

forceString :: String -> ()
forceString = foldr (\character rest -> character `seq` rest) ()
