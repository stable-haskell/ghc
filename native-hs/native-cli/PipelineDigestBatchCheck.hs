-- SPDX-License-Identifier: Apache-2.0
-- | Pure boundary checks for batch digest binding. This executable is a test
-- only and is never imported by the production pipeline.
module Main (main) where

import Control.Monad (unless)
import InstalledResources
  ( DigestRequest (..), DigestSnapshot (..), RefusalCode (..), ResourceRefusal (..) )
import PipelineDigestBatch (validateBatchDigests)

check :: String -> Bool -> IO ()
check label ok = do
  unless ok (fail label)
  putStrLn ("PASS " ++ label)

hashA, hashB :: String
hashA = replicate 64 'a'
hashB = replicate 64 'b'

request :: String -> FilePath -> Maybe String -> DigestRequest
request = DigestRequest

main :: IO ()
main = do
  let emptyResult = validateBatchDigests [] []
      first = request "first" "/assets/shared" Nothing
      second = request "second" "/assets/shared" Nothing
      ordered = [first, second]
      expectedMismatch label path = Left (ResourceRefusal DigestMismatch path
        (label ++ " changed; refusing substitution"))
      badCount = Left (ResourceRefusal DigestUnavailable "sha256sum batch"
        "batch digest count mismatch; refusing substitution")
  check "empty request list yields empty snapshots" (emptyResult == Right [])
  check "duplicate paths preserve request and digest order"
    (validateBatchDigests ordered [hashA, hashB] == Right
      [DigestSnapshot first hashA, DigestSnapshot second hashB])
  check "too few batch digests refuse"
    (validateBatchDigests ordered [hashA] == badCount)
  check "too many batch digests refuse"
    (validateBatchDigests [first] [hashA, hashB] == badCount)
  check "short lowercase digest refuses"
    (validateBatchDigests [first] [replicate 63 'a'] == Left
      (ResourceRefusal MalformedResource "/assets/shared" "provider returned malformed SHA-256"))
  check "uppercase digest refuses"
    (validateBatchDigests [first] [replicate 63 'a' ++ "A"] == Left
      (ResourceRefusal MalformedResource "/assets/shared" "provider returned malformed SHA-256"))
  let boundFirst = request "first" "/assets/first" (Just hashA)
      boundSecond = request "second" "/assets/second" (Just hashB)
  check "first expected binding mismatch refuses at its path"
    (validateBatchDigests [boundFirst, boundSecond] [hashB, hashB]
      == expectedMismatch "first" "/assets/first")
  check "later expected binding mismatch refuses at its path"
    (validateBatchDigests [boundFirst, boundSecond] [hashA, hashA]
      == expectedMismatch "second" "/assets/second")
  check "expected bindings accept exact ordered digests"
    (validateBatchDigests [boundFirst, boundSecond] [hashA, hashB]
      == Right [DigestSnapshot boundFirst hashA, DigestSnapshot boundSecond hashB])
  putStrLn "pipeline-digest-batch-checks 9"
