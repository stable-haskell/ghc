{-# LANGUAGE ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
--
-- Native-only executable probe for the C payload oracle. This does not
-- call the JVM-label imports in ManagedSpan.hs and makes no JVM claim.
module Main (main) where

import Control.Monad (unless)
import Data.Int (Int32, Int64)
import Data.Word (Word8, Word64)
import Foreign (Ptr, peekArray, withArray)
import System.Exit (exitFailure)

foreign import ccall unsafe "s0_realm_v1"
  cOracleRealm :: IO Word64

foreign import ccall unsafe "s0_capture_v1"
  cOracleCapture :: Ptr Word8 -> Int64 -> Int64 -> Int64 -> IO Word64

foreign import ccall unsafe "s0_writeback_v1"
  cOracleWriteback
    :: Word64 -> Word64 -> Ptr Word8 -> Int64 -> Int64 -> Int64 -> IO Int32

foreign import ccall unsafe "s0_release_v1"
  cOracleRelease :: Word64 -> Word64 -> IO Int32

main :: IO ()
main = do
  realm <- cOracleRealm
  if realm == 0
    then failProbe "realm creation returned refusal token 0"
    else do
      secondRealm <- cOracleRealm
      let realmRefused = secondRealm == 0
      let source = [10, 20, 30, 40, 50, 60]
      srcChecks <- withArray source $ \src -> do
        tok <- cOracleCapture src (byteLength source) 1 3
        secondTok <- cOracleCapture src (byteLength source) 0 1
        let entryOnly = tok /= 0 && secondTok == 0
        let destination = replicate 8 0xcc
        dstChecks <- withArray destination $ \dst -> do
          before <- peekArray (length destination) dst
          wrongRealmWrite <- cOracleWriteback (realm + 1) tok dst (byteLength destination) 2 3
          afterWrongRealm <- peekArray (length destination) dst
          mismatch <- cOracleWriteback realm tok dst (byteLength destination) 2 2
          afterMismatch <- peekArray (length destination) dst
          validWrite <- cOracleWriteback realm tok dst (byteLength destination) 2 3
          afterValid <- peekArray (length destination) dst
          released <- cOracleRelease realm tok
          staleWrite <- cOracleWriteback realm tok dst (byteLength destination) 2 3
          afterStale <- peekArray (length destination) dst
          pure
            [ ("wrong-realm writeback refused without mutation",
                 wrongRealmWrite == (-6) && afterWrongRealm == before)
            , ("length mismatch refused without mutation",
                 mismatch == (-1) && afterMismatch == before)
            , ("nonzero-offset writeback copied captured source bytes",
                 validWrite == 0 && afterValid == [0xcc, 0xcc, 20, 30, 40, 0xcc, 0xcc, 0xcc])
            , ("release succeeds and stale writeback preserves destination",
                 released == 0 && staleWrite == (-5) && afterStale == afterValid)
            ]
        wrongRealmRelease <- cOracleRelease (realm + 1) tok
        doubleRelease <- cOracleRelease realm tok
        pure
          ([ ("one live snapshot; second capture refused", entryOnly)
           , ("wrong-realm release refused", wrongRealmRelease == (-2))
           , ("double release is stale", doubleRelease == (-1))
           ] ++ dstChecks)

      let zeroSource = [7]
      zeroChecks <- withArray zeroSource $ \src -> do
        tok <- cOracleCapture src (byteLength zeroSource) 0 0
        let zeroDestination = [0xaa, 0xbb]
        dstChecks <- withArray zeroDestination $ \dst -> do
          before <- peekArray (length zeroDestination) dst
          status <- cOracleWriteback realm tok dst (byteLength zeroDestination) 1 0
          after <- peekArray (length zeroDestination) dst
          released <- cOracleRelease realm tok
          pure
            [ ("zero-length capture returns a live token", tok /= 0)
            , ("zero-length writeback succeeds without touching sentinels",
                 status == 0 && after == before)
            , ("zero-length snapshot releases", released == 0)
            ]
        pure dstChecks

      capacityChecks <- do
        let payload = take 4096 (cycle [0 .. 255])
            tooLarge = take 4097 (cycle [0 .. 255])
            initial = replicate 4100 0xee
        withArray tooLarge $ \largeSrc -> do
          refused <- cOracleCapture largeSrc (byteLength tooLarge) 0 (byteLength tooLarge)
          exactChecks <- withArray payload $ \src -> do
            tok <- cOracleCapture src (byteLength payload) 0 (byteLength payload)
            dstChecks <- withArray initial $ \dst -> do
              status <- cOracleWriteback realm tok dst (byteLength initial) 2 (byteLength payload)
              actual <- peekArray (length initial) dst
              released <- cOracleRelease realm tok
              pure
                [ ("4096-byte boundary copies exact payload and keeps sentinels",
                     status == 0 && actual == [0xee, 0xee] ++ payload ++ [0xee, 0xee])
                , ("4096-byte snapshot releases", released == 0)
                ]
            pure
              ([ ("4097-byte capture is refused", refused == 0)
               , ("4096-byte capture returns a live token", tok /= 0)
               ] ++ dstChecks)
          pure exactChecks

      let checks =
            [("realm serial is nonzero", realm /= 0),
             ("only one realm is admitted", realmRefused)]
            ++ srcChecks ++ zeroChecks ++ capacityChecks
      results <- mapM report checks
      unless (and results) exitFailure

failProbe :: String -> IO a
failProbe message = do
  putStrLn ("FAIL " ++ message)
  exitFailure

report :: (String, Bool) -> IO Bool
report (label, ok) = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

byteLength :: [Word8] -> Int64
byteLength = fromIntegral . length
