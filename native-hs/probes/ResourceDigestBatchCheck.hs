-- SPDX-License-Identifier: Apache-2.0
-- | Focused pure parser/gate checks plus optional real supervised sha256sum
-- cases. Build/run instructions and the intentionally UNRUN qualification
-- status are in README.md.
module Main (main) where

import Control.Exception (bracket, throwIO)
import Control.Monad (forM_)
import qualified Data.ByteString as ByteString
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Word (Word8)
import Capture (CaptureFailure (..), DrainOutcome (..))
import DriverBinding (supervisorTerminal)
import ProcAdapter (ProcOutcome (..))
import ResourceDigestBatch
import SupervisedCapture
  ( CapturedOutcome (..)
  )
import System.Directory
  ( createDirectory
  , getTemporaryDirectory
  , removeDirectoryRecursive
  , removeFile
  , withCurrentDirectory
  )
import System.Environment (getArgs)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)

check :: String -> Bool -> IO ()
check label ok = if ok then putStrLn ("PASS " ++ label)
  else throwIO (userError ("FAIL " ++ label))

asciiBytes :: String -> [Word8]
asciiBytes = map (fromIntegral . fromEnum)

utf8Bytes :: String -> [Word8]
utf8Bytes = ByteString.unpack . TextEncoding.encodeUtf8 . Text.pack

record :: String -> String -> [Word8]
record digest path = asciiBytes (digest ++ " *") ++ utf8Bytes path ++ [0]

goodA, goodB :: String
goodA = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
goodB = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"

cleanDrain :: [Word8] -> DrainOutcome
cleanDrain bytes = DrainOutcome bytes (length bytes) False 0 True False

cleanCaptured :: [Word8] -> CapturedOutcome
cleanCaptured stdoutBytes = CapturedOutcome ProcOk
  (Right (cleanDrain stdoutBytes))
  (Right (cleanDrain (asciiBytes supervisorTerminal)))

failureCaptured :: CapturedOutcome
failureCaptured = CapturedOutcome (ProcExit 1)
  (Right (cleanDrain []))
  (Right (cleanDrain (asciiBytes supervisorTerminal)))

main :: IO ()
main = do
  let spacePath = "with space"
      newlinePath = "line\nbreak"
      backslashPath = "with\\slash"
      paths = [spacePath, newlinePath, backslashPath, spacePath]
      valid = record goodA spacePath
        ++ record goodB newlinePath
        ++ record goodA backslashPath
        ++ record goodB spacePath
      records = parseSha256ZeroOutput paths valid
  check "raw --zero records preserve paths and duplicate positions"
    (records == Right [goodA, goodB, goodA, goodB])
  check "wrong pathname refuses" (isLeft (parseSha256ZeroOutput ["other"] (record goodA "with space")))
  check "reordered records refuse" (isLeft (parseSha256ZeroOutput ["a", "b"]
    (record goodB "b" ++ record goodA "a")))
  check "uppercase digest refuses" (isLeft (parseSha256ZeroOutput ["a"]
    (record (map toUpperAscii goodA) "a")))
  check "truncated record refuses" (isLeft (parseSha256ZeroOutput ["a"]
    (asciiBytes (goodA ++ " *a"))))
  check "missing record refuses" (isLeft (parseSha256ZeroOutput ["a", "b"] (record goodA "a")))
  check "extra record refuses" (isLeft (parseSha256ZeroOutput ["a"]
    (record goodA "a" ++ record goodB "b")))
  check "path bytes use explicit UTF-8" (parseSha256ZeroOutput ["λ"]
    (record goodA "λ") == Right [goodA])
  check "record with invalid digest length refuses" (isLeft
    (parseSha256ZeroOutput ["a"] (asciiBytes (take 63 goodA ++ " *a") ++ [0])))
  check "exact 64-path batch boundary"
    (fmap length (planDigestBatches (replicate maxBatchPaths "x")) == Right 1)
  check "65 paths split into two bounded batches"
    (fmap (map length) (planDigestBatches (replicate (maxBatchPaths + 1) "x"))
      == Right [maxBatchPaths, 1])
  check "exact argv byte cap fits one batch"
    (fmap (map length) (planDigestBatches [replicate (maxBatchPathBytes - 1) 'x'])
      == Right [1])
  check "one byte beyond argv cap refuses"
    (isLeft (planDigestBatches [replicate maxBatchPathBytes 'x']))
  check "exact aggregate 1 MiB path-byte cap fits"
    (fmap (sum . map length) (planDigestBatches
      (replicate 32 (replicate (maxBatchPathBytes - 1) 'x'))) == Right 32)
  check "one path beyond aggregate 1 MiB cap refuses"
    (isLeft (planDigestBatches
      (replicate 33 (replicate (maxBatchPathBytes - 1) 'x'))))
  check "empty path refuses" (isLeft (planDigestBatches [""]))
  check "NUL path refuses" (isLeft (planDigestBatches ["nul\0path"]))
  check "bare dash refuses stdin interpretation" (isLeft (planDigestBatches ["-"]))
  check "dot-slash dash remains a file path"
    (planDigestBatches ["./-"] == Right [["./-"]])
  check "absolute dash filename remains a file path"
    (planDigestBatches ["/tmp/-"] == Right [["/tmp/-"]])
  check "unpaired surrogate path refuses" (isLeft (planDigestBatches [[toEnum 0xd800]]))
  check "exact output cap matches complete --zero record"
    (batchOutputCap ["a"] == Right (length (record goodA "a")))
  check "output cap request cannot span batches"
    (isLeft (batchOutputCap (replicate (maxBatchPaths + 1) "x")))
  check "aggregate path-count cap refuses"
    (isLeft (planDigestBatches (replicate (maxTotalPaths + 1) "x")))

  let accepted = acceptCapturedOutput ["a"] (cleanCaptured (record goodA "a"))
      noTerminal = CapturedOutcome ProcOk (Right (cleanDrain (record goodA "a")))
        (Right (cleanDrain []))
      capped = CapturedOutcome ProcOk
        (Right ((cleanDrain (record goodA "a")) {doCapped = True}))
        (Right (cleanDrain (asciiBytes supervisorTerminal)))
      partial = CapturedOutcome ProcOk
        (Right ((cleanDrain (record goodA "a")) {doEOF = False}))
        (Right (cleanDrain (asciiBytes supervisorTerminal)))
      stdoutBound = CapturedOutcome ProcOk
        (Right ((cleanDrain (record goodA "a")) {doHitDrainBound = True}))
        (Right (cleanDrain (asciiBytes supervisorTerminal)))
      stderrCapped = CapturedOutcome ProcOk
        (Right (cleanDrain (record goodA "a")))
        (Right ((cleanDrain (asciiBytes supervisorTerminal)) {doCapped = True}))
      stderrPartial = CapturedOutcome ProcOk
        (Right (cleanDrain (record goodA "a")))
        (Right ((cleanDrain (asciiBytes supervisorTerminal)) {doEOF = False}))
      stderrBound = CapturedOutcome ProcOk
        (Right (cleanDrain (record goodA "a")))
        (Right ((cleanDrain (asciiBytes supervisorTerminal)) {doHitDrainBound = True}))
      hitBound = CapturedOutcome ProcOk
        (Left (CaptureFailure (cleanDrain []) "stdout bound"))
        (Right (cleanDrain (asciiBytes supervisorTerminal)))
  check "captured acceptance requires complete successful run" (accepted == Right [goodA])
  check "nonzero tool exit refuses" (isLeft (acceptCapturedOutput ["a"] failureCaptured))
  check "wrong supervisor terminal refuses" (isLeft (acceptCapturedOutput ["a"] noTerminal))
  check "capped stream refuses" (isLeft (acceptCapturedOutput ["a"] capped))
  check "partial stream refuses" (isLeft (acceptCapturedOutput ["a"] partial))
  check "stdout drain-bound hit refuses" (isLeft (acceptCapturedOutput ["a"] stdoutBound))
  check "stderr cap hit refuses" (isLeft (acceptCapturedOutput ["a"] stderrCapped))
  check "stderr non-EOF refuses" (isLeft (acceptCapturedOutput ["a"] stderrPartial))
  check "stderr drain-bound hit refuses" (isLeft (acceptCapturedOutput ["a"] stderrBound))
  check "capture failure refuses" (isLeft (acceptCapturedOutput ["a"] hitBound))

  -- Requiring a policy must be decided before touching tools or inputs.
  -- Bottom-valued arguments make an accidental legacy fallback observable.
  unbound <- policyShaProvider Nothing
    (error "unbound supervisor evaluated") (error "unbound digest tool evaluated")
    (error "unbound timeout evaluated") (error "unbound CPU limit evaluated")
    (error "unbound input evaluated")
  check "single-file provider refuses an absent policy before tool access"
    (unbound == Left "digest stage policy binding required")
  unavailable <- policyShaProvider (Just (Left "missing recorded runtime roots"))
    (error "unavailable supervisor evaluated") (error "unavailable digest tool evaluated")
    (error "unavailable timeout evaluated") (error "unavailable CPU limit evaluated")
    (error "unavailable input evaluated")
  check "single-file provider preserves unavailable-policy refusal without fallback"
    (unavailable == Left "digest stage environment unavailable: missing recorded runtime roots")
  badPath <- policyShaProvider (Just (Right ([], "")))
    (error "invalid-path supervisor evaluated") (error "invalid-path digest tool evaluated")
    1 1 "nul\0path"
  check "bound single-file provider retains pre-launch path validation"
    (isLeft badPath)
  stdinPath <- policyShaProvider (Just (Right ([], "")))
    (error "stdin-path supervisor evaluated") (error "stdin-path digest tool evaluated")
    1 1 "-"
  check "bound single-file provider refuses implicit stdin before tool access"
    (isLeft stdinPath)

  args <- getArgs
  case args of
    [] -> putStrLn "SKIP real supervised sha256sum seam (pass SUPERVISOR SHA256SUM)"
    [supervisor, shaExe] -> realIo supervisor shaExe
    _ -> throwIO (userError "usage: check [SUPERVISOR SHA256SUM]")

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

toUpperAscii :: Char -> Char
toUpperAscii c | c >= 'a' && c <= 'f' = toEnum (fromEnum c - 32)
               | otherwise = c

realIo :: FilePath -> FilePath -> IO ()
realIo supervisor shaExe = bracket fresh removeDirectoryRecursive $ \root -> do
  let firstPath = root </> "space name"
      dashPath = root </> "-"
      paths = [ firstPath, root </> "line\nbreak"
              , root </> "back\\slash", root </> "unicode-λ"]
  forM_ paths $ \path -> writeFile path "abc"
  writeFile dashPath "abc"
  result <- digestPaths Nothing supervisor shaExe 10 5 paths
  check "real supervised sha256sum hashes special paths"
    (result == Right (replicate (length paths) goodA))
  repeated <- digestPaths Nothing supervisor shaExe 10 5 [firstPath, firstPath]
  check "real supervised sha256sum preserves duplicate positions"
    (repeated == Right [goodA, goodA])
  absoluteDash <- digestPaths Nothing supervisor shaExe 10 5 [dashPath]
  check "real absolute dash filename hashes as a file" (absoluteDash == Right [goodA])
  relativeDash <- withCurrentDirectory root
    (digestPaths Nothing supervisor shaExe 10 5 ["./-"])
  check "real dot-slash dash filename hashes as a file" (relativeDash == Right [goodA])
  missing <- digestPaths Nothing supervisor shaExe 10 5 [root </> "missing file"]
  check "real missing path refuses whole batch" (isLeft missing)
  where
    fresh = do
      tmp <- getTemporaryDirectory
      (path, handle) <- openTempFile tmp "resource-digest-batch-"
      hClose handle
      removeFile path
      createDirectory path
      pure path
