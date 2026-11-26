-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused regression for the boot-validator resource-verifier seam.
-- This exercises the same helper used by both the pre- and post-validation
-- digest phases; it does not launch tools or qualify the boot validator.
module Main where

import Data.IORef (modifyIORef', newIORef, readIORef)
import InstalledResources
  ( DigestRequest (..)
  , DigestSnapshot (..)
  , DiscoveredResources (..)
  , InstalledLayout (..)
  , JavaBinding (..)
  , RefusalCode (..)
  , ResourceRefusal (..)
  , digestPath
  )
import Pipeline (ResourceVerifier)
import PipelineDigestBatch (validateBatchDigests)
import SourceToJar (rehashBootReceiptDocs, verifyBootResourceDigests)
import System.Exit (exitFailure)

main :: IO ()
main = do
  failures <- sequence
    [ suppliedVerifierIsFreshAndOrdered
    , legacyProviderRemainsAvailable
    , verifierMismatchRefuses
    , verifierRefusalIsPreserved
    , receiptDocsUseFreshOrderedBatch
    , receiptDocsRejectBatchIdentityAndShapeErrors
    , receiptDocsRehashFreshAndRefuseMutation
    ]
  if sum failures == 0 then pure () else exitFailure

hashA, hashB, hashOther :: String
hashA = replicate 64 'a'
hashB = replicate 64 'b'
hashOther = replicate 64 'c'

layout :: InstalledLayout
layout = InstalledLayout
  { installHome = "/owned/home"
  , frontendExe = "/owned/home/bin/ghc"
  , compilerJar = "/owned/home/compiler.jar"
  , rtsJar = "/owned/home/rts.jar"
  , bcprovJar = "/owned/home/bcprov.jar"
  , validatorJar = "/owned/home/validator.jar"
  , rtsClasses = "/owned/home/rts"
  , nativeDir = "/owned/home/native"
  , licensesDir = "/owned/home/licenses"
  , validatorSchema = "/owned/home/schema.json"
  , bootlibIndex = "/owned/home/bootlib.index.json"
  , jdkRecord = "/owned/home/jdk-home.txt"
  , frontendToolsRecord = "/owned/home/frontend-tools.txt"
  , toolRuntimeRootsRecord = "/owned/home/tool-runtime-read-roots.txt"
  , toolRuntimeSeedsRecord = "/owned/home/tool-runtime-read-seeds.txt"
  , frontendProducerSeedsRecord = "/owned/home/frontend-producer-seeds.txt"
  }

requestA, requestB :: DigestRequest
requestA = DigestRequest "boot document" "/owned/boot/a.jstg.json" (Just hashA)
requestB = DigestRequest "boot document" "/owned/boot/b.jstg.json" (Just hashB)

resources :: DiscoveredResources
resources = DiscoveredResources
  { discoveredLayout = layout
  , discoveredJava = RecordedJava "/jdk/bin/java"
  , frontendToolsDirs = []
  , bootDocs = []
  , digestRequests = [requestA, requestB]
  , pendingChecks = []
  , toolRuntimeRoots = []
  , toolRuntimeSeeds = []
  , frontendProducerSeeds = []
  }

check :: String -> Bool -> IO Int
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure (if ok then 0 else 1)

suppliedVerifierIsFreshAndOrdered :: IO Int
suppliedVerifierIsFreshAndOrdered = do
  calls <- newIORef ([] :: [[FilePath]])
  providerCalls <- newIORef ([] :: [FilePath])
  let verifier :: ResourceVerifier
      verifier found = do
        modifyIORef' calls (++ [map digestPath (digestRequests found)])
        pure (validateBatchDigests (digestRequests found) [hashA, hashB])
      provider path = do
        modifyIORef' providerCalls (++ [path])
        pure (Right (if path == digestPath requestA then hashA else hashB))
  pre <- verifyBootResourceDigests (Just verifier) provider resources
  post <- verifyBootResourceDigests (Just verifier) provider resources
  actualCalls <- readIORef calls
  actualProviderCalls <- readIORef providerCalls
  check "supplied verifier runs fresh for pre and post in request order"
    (pre == Right [DigestSnapshot requestA hashA, DigestSnapshot requestB hashB]
      && post == pre
      && actualCalls == replicate 2 [digestPath requestA, digestPath requestB]
      && null actualProviderCalls)

legacyProviderRemainsAvailable :: IO Int
legacyProviderRemainsAvailable = do
  calls <- newIORef ([] :: [FilePath])
  let provider path = do
        modifyIORef' calls (++ [path])
        pure (Right (if path == digestPath requestA then hashA else hashB))
  result <- verifyBootResourceDigests Nothing provider resources
  actualCalls <- readIORef calls
  check "absent verifier retains per-path legacy provider"
    (result == Right [DigestSnapshot requestA hashA, DigestSnapshot requestB hashB]
      && actualCalls == [digestPath requestA, digestPath requestB])

verifierMismatchRefuses :: IO Int
verifierMismatchRefuses = do
  let mismatch :: ResourceVerifier
      mismatch found = pure (validateBatchDigests (digestRequests found) [hashOther, hashB])
  result <- verifyBootResourceDigests (Just mismatch) (\_ -> pure (Right hashA)) resources
  check "supplied verifier mismatch is not replaced by legacy success"
    (case result of
      Left refusal -> refusalCode refusal == DigestMismatch
        && refusalPath refusal == digestPath requestA
      Right _ -> False)

verifierRefusalIsPreserved :: IO Int
verifierRefusalIsPreserved = do
  let refusal = ResourceRefusal DigestUnavailable "batch" "controlled refusal"
      refusing :: ResourceVerifier
      refusing _ = pure (Left refusal)
  result <- verifyBootResourceDigests (Just refusing) (\_ -> pure (Right hashA)) resources
  check "supplied verifier refusal is preserved"
    (result == Left refusal)

receiptDocsUseFreshOrderedBatch :: IO Int
receiptDocsUseFreshOrderedBatch = do
  calls <- newIORef ([] :: [[DigestRequest]])
  providerCalls <- newIORef ([] :: [FilePath])
  let bindings = [(digestPath requestA, hashA), (digestPath requestB, hashB)]
      verifier found = do
        modifyIORef' calls (++ [digestRequests found])
        pure (validateBatchDigests (digestRequests found) [hashA, hashB])
      provider path = do
        modifyIORef' providerCalls (++ [path])
        pure (Right (if path == digestPath requestA then hashA else hashB))
  batched <- rehashBootReceiptDocs (Just verifier) provider resources bindings
  legacy <- rehashBootReceiptDocs Nothing provider resources bindings
  actualCalls <- readIORef calls
  actualProviderCalls <- readIORef providerCalls
  let expectedRequests =
        [ DigestRequest "boot document" (digestPath requestA) (Just hashA)
        , DigestRequest "boot document" (digestPath requestB) (Just hashB)
        ]
  check "receipt docs use fresh ordered batch and preserve legacy equivalence"
    (batched == Right bindings && legacy == Right bindings
      && actualCalls == [expectedRequests]
      && actualProviderCalls == map digestPath [requestA, requestB])

receiptDocsRejectBatchIdentityAndShapeErrors :: IO Int
receiptDocsRejectBatchIdentityAndShapeErrors = do
  let bindings = [(digestPath requestA, hashA), (digestPath requestB, hashB)]
      reqA = DigestRequest "boot document" (digestPath requestA) (Just hashA)
      reqB = DigestRequest "boot document" (digestPath requestB) (Just hashB)
      run answers = rehashBootReceiptDocs (Just (\_ -> pure (Right answers)))
        (\_ -> pure (Right hashA)) resources bindings
  reordered <- run [DigestSnapshot reqB hashB, DigestSnapshot reqA hashA]
  short <- run [DigestSnapshot (reqA) hashA]
  extra <- run [DigestSnapshot (reqA) hashA, DigestSnapshot (reqB) hashB, DigestSnapshot (reqB) hashB]
  malformed <- run [DigestSnapshot (reqA) "bad", DigestSnapshot (reqB) hashB]
  wrongDigest <- run [DigestSnapshot (reqA) hashOther, DigestSnapshot (reqB) hashB]
  duplicate <- run [DigestSnapshot (reqA) hashA, DigestSnapshot (reqA) hashA]
  wrongLabel <- run [DigestSnapshot (reqA) hashA, DigestSnapshot (DigestRequest "other label" (digestPath requestB) (Just hashB)) hashB]
  wrongPath <- run [DigestSnapshot (reqA) hashA, DigestSnapshot (DigestRequest "boot document" "/owned/boot/other.jstg.json" (Just hashB)) hashB]
  wrongExpected <- run [DigestSnapshot (reqA) hashA, DigestSnapshot (DigestRequest "boot document" (digestPath requestB) (Just hashOther)) hashB]
  check "receipt docs reject reordered, duplicate, short, extra, malformed, changed hashes, and altered requests"
    (all isLeft [reordered, duplicate, short, extra, malformed, wrongDigest, wrongLabel, wrongPath, wrongExpected])
  where
    isLeft (Left _) = True
    isLeft _ = False

receiptDocsRehashFreshAndRefuseMutation :: IO Int
receiptDocsRehashFreshAndRefuseMutation = do
  calls <- newIORef (0 :: Int)
  let bindings = [(digestPath requestA, hashA), (digestPath requestB, hashB)]
      verifier found = do
        n <- readIORef calls
        modifyIORef' calls (+ 1)
        let hashes = if n == 0 then [hashA, hashB] else [hashOther, hashB]
        pure (validateBatchDigests (digestRequests found) hashes)
  first <- rehashBootReceiptDocs (Just verifier) (\_ -> pure (Right hashA)) resources bindings
  second <- rehashBootReceiptDocs (Just verifier) (\_ -> pure (Right hashA)) resources bindings
  actualCalls <- readIORef calls
  check "receipt docs are freshly batched and changed content refuses"
    (first == Right bindings && either (const True) (const False) second
      && actualCalls == 2)
