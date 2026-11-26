-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Standalone bounded syntax probe. This is not schema validation/admission.
--
-- BootCanonicalJsonProbe [--timings] DOCUMENT
-- The caller binds the path and tool. The probe accepts one document up to
-- the decoder's fixed 16 MiB byte/raw-character ceiling.
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
module Main (main) where

import BootCanonicalJson (BootDecodeFailure (..), decodeBootCanonical)
import BoundedInput (BoundedInput (..), readBoundedInput)
import Control.Exception (evaluate)
import GHC.Clock (getMonotonicTimeNSec)
import Jstg.Json (JVal (..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

documentByteCap :: Integer
documentByteCap = 16 * 1024 * 1024

main :: IO ()
main = getArgs >>= \case
  [path] -> probe False path
  ["--timings", path] -> probe True path
  _ -> hPutStrLn stderr "usage: BootCanonicalJsonProbe [--timings] DOCUMENT" >> exitFailure

probe :: Bool -> FilePath -> IO ()
probe timings path = do
  input <- timed timings "read_utf8_force" forceInput
    (readBoundedInput documentByteCap path) >>= require
  decoded <- timed timings "canonical_decode_force_tree" forceDecode
    (pure (decodeBootCanonical (decodedText input)))
  case decoded of
    Left failure -> hPutStrLn stderr ("canonical_refusal " ++ show failure) >> exitFailure
    Right value -> do
      (nodes, deepest, keys) <- timed timings "result_shape_walk" forceShape
        (pure (shape value))
      putStrLn ("document_bytes " ++ show (byteCount input))
      putStrLn ("value_nodes " ++ show nodes)
      putStrLn ("max_container_depth " ++ show deepest)
      putStrLn ("object_keys " ++ show keys)

require :: Show err => Either err BoundedInput -> IO BoundedInput
require (Left failure) = hPutStrLn stderr (show failure) >> exitFailure
require (Right input) = pure input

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
  hPutStrLn stderr ("phase_ns " ++ label ++ " " ++ show (end - start))
  pure value

forceInput :: Either err BoundedInput -> ()
forceInput (Left _) = ()
forceInput (Right input) = byteCount input `seq` forceString (decodedText input)

forceDecode :: Either BootDecodeFailure JVal -> ()
forceDecode (Left failure) = forceString (show failure)
forceDecode (Right value) = forceValue value

forceValue :: JVal -> ()
forceValue root = visit [root]
  where
    visit [] = ()
    visit (value : rest) = case value of
      JNull -> visit rest
      JBool boolean -> boolean `seq` visit rest
      JNum number -> forceString number `seq` visit rest
      JStr string -> forceString string `seq` visit rest
      JArr values -> visit (values ++ rest)
      JObj fields -> visit (foldr (\(key, child) pending ->
        forceString key `seq` child : pending) rest fields)

forceString :: String -> ()
forceString = go
  where
    go [] = ()
    go (character : rest) = character `seq` go rest

shape :: JVal -> (Integer, Integer, Integer)
shape root = walk 0 0 0 [(0, root)]
  where
    walk !nodes !deepest !keys [] = (nodes, deepest, keys)
    walk !nodes !deepest !keys ((depth, value) : rest) =
      let (children, childKeys) = case value of
            JObj fields -> (map snd fields, toInteger (length fields))
            JArr values -> (values, 0)
            _ -> ([], 0)
          container = case value of
            JObj _ -> True
            JArr _ -> True
            _ -> False
          childDepth = if container then depth + 1 else depth
          maxDepth = if container then max deepest childDepth else deepest
          childrenAtDepth = map (\child -> (childDepth, child)) children
      in walk (nodes + 1) maxDepth (keys + childKeys)
           (childrenAtDepth ++ rest)

forceShape :: (Integer, Integer, Integer) -> ()
forceShape (nodes, depth, keys) = nodes `seq` depth `seq` keys `seq` ()
