-- SPDX-License-Identifier: Apache-2.0
-- | Bounded multi-file SHA-256 through the existing supervised process
-- capture boundary. Hashing remains the pinned GNU @sha256sum@ tool's job;
-- this module only constructs argv and checks its NUL-delimited records.
--
-- Paths are encoded as UTF-8 for the @sha256sum --zero@ echo check, using the
-- same explicit UTF-8 representation as installed metadata. GHC's process
-- layer encodes argv using its filesystem encoding. If that encoding differs
-- from UTF-8 for a path, the tool's echoed bytes will not match and the batch
-- refuses. This is fail-closed: no digest is accepted for a path whose byte
-- identity cannot be confirmed.
module ResourceDigestBatch
  ( maxBatchPaths
  , maxBatchPathBytes
  , maxTotalPaths
  , digestPaths
  , policyShaProvider
  , planDigestBatches
  , batchOutputCap
  , parseSha256ZeroOutput
  , acceptCapturedOutput
  ) where

import qualified Data.ByteString as ByteString
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Word (Word8)
import DriverBinding (supervisorTerminal)
import Capture (DrainOutcome (..))
import CompilerPolicy (StageInputs (..))
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import StagePolicyIO
  ( PolicyBind
  , makePolicyDir
  , resolveExecTarget
  , withFreshPolicyRoot
  , withStagedPolicy
  , wrapRequestArgv
  )
import SupervisedCapture
  ( CaptureCaps (..)
  , CapturedOutcome (..)
  , runCaptured
  , runCapturedIn
  )
import System.Directory (getTemporaryDirectory)
import System.FilePath ((</>))

-- The limits bound argv, retained output, and the number of supervised
-- launches even if a malformed caller supplies an enormous list. These are
-- deliberately far below Capture's 8 MiB kept / 64 MiB drain ceilings.
maxBatchPaths :: Int
maxBatchPaths = 64

maxBatchPathBytes :: Int
maxBatchPathBytes = 32768

maxTotalPaths :: Int
maxTotalPaths = 4096

maxTotalPathBytes :: Int
maxTotalPathBytes = 1048576

stdoutDrainBytes :: Int
stdoutDrainBytes = 65536

stderrCapBytes, stderrDrainBytes :: Int
stderrCapBytes = 4096
stderrDrainBytes = 4096

data EncodedPath = EncodedPath
  { encodedPathText :: !FilePath
  , encodedPathBytes :: ![Word8]
  }

-- | Single-file provider for callers which require a staged digest child.
-- Unlike 'digestPaths', this entry never accepts the legacy 'Nothing' mode.
-- It preserves the batch implementation's path-echo, complete-capture and
-- supervisor checks, using one path and requiring exactly one result. A
-- policy refusal never falls back to 'DriverBinding.shaProvider'. This is an
-- additive integration seam; selecting it in an installed CLI is separate.
-- Policy coverage alone does not prove Python execution or read exclusion.
policyShaProvider :: PolicyBind -> FilePath -> FilePath -> Double -> Double
  -> FilePath -> IO (Either String String)
policyShaProvider Nothing _ _ _ _ _ =
  pure (Left "digest stage policy binding required")
policyShaProvider (Just (Left why)) _ _ _ _ _ =
  pure (Left ("digest stage environment unavailable: " ++ why))
policyShaProvider binding@(Just (Right _)) supervisor shaExe timeoutSecs cpuSecs path = do
  result <- digestPaths binding supervisor shaExe timeoutSecs cpuSecs [path]
  pure $ case result of
    Left why -> Left why
    Right [digest] -> Right digest
    Right _ -> Left "digest stage returned an invalid single-file result count"

-- | Hash every path with bounded GNU sha256sum batches. Results preserve the
-- input order, including repeated paths. Any failed batch refuses the whole
-- call; callers must not use partial results for integrity admission.
-- 'Nothing' runs the legacy unsandboxed launch byte-identical; any other
-- binding stages one fresh policy per chunk (the chunk files are the
-- readable set, so no caller stage is needed), grants each validated
-- executable alias and canonical target, and wraps the original tool argv.
-- Invocation spelling is retained because multicall tools dispatch on
-- argv[0]; every policy or capture violation refuses fail-closed. The staged
-- path uses its private child-tmp directory as cwd. Policy binding already
-- requires canonical input paths there; the unbound path keeps inherited cwd
-- so relative input names retain their existing meaning.
digestPaths :: PolicyBind -> FilePath -> FilePath -> Double -> Double -> [FilePath]
  -> IO (Either String [String])
digestPaths bind supervisor shaExe timeoutSecs cpuSecs paths =
  case planEncodedPaths paths of
    Left why -> pure (Left why)
    Right chunks -> case bind of
      Nothing -> runChunks supervisor shaExe supervisor shaExe chunks
      Just (Left why) ->
        pure (Left ("digest stage environment unavailable: " ++ why))
      Just (Right _) -> do
        supT <- resolveExecTarget supervisor
        shaT <- resolveExecTarget shaExe
        case (supT, shaT) of
          (Left why, _) -> pure (Left ("digest supervisor unresolvable: " ++ why))
          (_, Left why) -> pure (Left ("digest sha256sum unresolvable: " ++ why))
          (Right supTarget, Right shaTarget) ->
            runChunks supervisor shaExe supTarget shaTarget chunks
  where
    runChunks _ _ _ _ [] = pure (Right [])
    runChunks supInvocation shaInvocation supTarget shaTarget (chunk : rest) = do
      result <- runChunk bind supInvocation shaInvocation supTarget shaTarget chunk
      case result of
        Left why -> pure (Left why)
        Right hashes -> do
          remaining <- runChunks supInvocation shaInvocation supTarget shaTarget rest
          pure ((hashes ++) <$> remaining)

    runChunk chunkBind supInvocation shaInvocation supTarget shaTarget chunk = do
      let files = map encodedPathText chunk
          expectedBytes = sum (map (length . encodedPathBytes) chunk)
          outputCap = expectedBytes + 67 * length chunk
          request = SupervisedRequest supInvocation shaInvocation
            (["--binary", "--zero", "--"] ++ files)
            timeoutSecs cpuSecs timeoutSecs
          caps = CaptureCaps
            { capStdout = outputCap
            , drainStdout = stdoutDrainBytes
            , capStderr = stderrCapBytes
            , drainStderr = stderrDrainBytes
            }
          runWrapped wrapped = do
            captured <- runCaptured wrapped caps
            pure (acceptCapturedOutput files captured)
          runWrappedIn cwd wrapped = do
            captured <- runCapturedIn cwd wrapped caps
            pure (acceptCapturedOutput files captured)
      case chunkBind of
        Nothing -> runWrapped request
        Just (Left why) -> pure (Left ("digest stage environment unavailable: " ++ why))
        Just (Right (toolReads, pathVar)) -> do
          parent <- getTemporaryDirectory
          outcome <- withFreshPolicyRoot parent "digest" $ \root -> do
            madePolicy <- makePolicyDir (root </> "policy")
            case madePolicy of
              Left why -> pure (Left why)
              Right policyDir -> do
                madeTmp <- makePolicyDir (root </> "child-tmp")
                case madeTmp of
                  Left why -> pure (Left why)
                  Right childTmp -> do
                    -- Sibling shape: the policy stages in the empty
                    -- root/policy directory while the child TMPDIR is
                    -- the sibling root/child-tmp. Nesting child-tmp
                    -- inside the policy directory would make it
                    -- non-empty and every chunk would refuse; a policy
                    -- file inside its own writable root is refused by
                    -- checkPolicyDir either way.
                    let inputs = StageInputs
                          { readablePaths = files ++ toolReads ++ [childTmp]
                          , writableRoots = [childTmp]
                          , allowedExecs =
                              [ supInvocation, supTarget, shaInvocation, shaTarget
                              , "/usr/bin/env", "/usr/bin/sandbox-exec"
                              ]
                          , pinnedEnv = [("LC_ALL", "C"), ("PATH", pathVar), ("TMPDIR", childTmp)]
                          }
                    staged <- withStagedPolicy policyDir inputs $ \(eff, profile) ->
                      case wrapRequestArgv eff profile
                        (shaInvocation : ["--binary", "--zero", "--"] ++ files) of
                        Left why -> pure (Left ("digest stage policy refused: " ++ why))
                        Right [] -> pure (Left "digest stage policy produced empty argv")
                        Right (exe : args) ->
                          -- The capture runs INSIDE the staging callback:
                          -- returning a request and running it outside
                          -- would execute after the profile is deleted.
                          runWrappedIn childTmp
                            (SupervisedRequest supInvocation exe args timeoutSecs cpuSecs timeoutSecs)
                    pure $ case staged of
                      Left why -> Left why
                      Right inner -> inner
          pure $ case outcome of
            Left why -> Left why
            Right inner -> inner

-- | Validate a captured run and parse all records. This seam is pure so
-- malformed and partial supervisor outcomes can be tested without processes.
acceptCapturedOutput :: [FilePath] -> CapturedOutcome -> Either String [String]
acceptCapturedOutput paths captured = case
    (coProc captured, coStdout captured, coStderr captured) of
  (ProcOk, Right out, Right err)
    | doEOF out && doEOF err
    , not (doCapped out) && not (doCapped err)
    , not (doHitDrainBound out) && not (doHitDrainBound err)
    , map byteChar (doKept err) == supervisorTerminal ->
        parseSha256ZeroOutput paths (doKept out)
  _ -> Left ("sha256sum batch run incomplete: " ++ show captured)

-- | Parse GNU coreutils @sha256sum --binary --zero@ output. Each record is
-- exactly 64 lowercase hex bytes, space, @*@, the exact UTF-8 path bytes,
-- and NUL. Record order and multiplicity must match argv exactly.
parseSha256ZeroOutput :: [FilePath] -> [Word8] -> Either String [String]
parseSha256ZeroOutput paths raw = do
  encoded <- encodePaths paths
  if length encoded > maxBatchPaths
    then Left "sha256sum batch output parser refused: too many paths"
    else if sum [length (encodedPathBytes path) + 1 | path <- encoded] > maxBatchPathBytes
         then Left "sha256sum batch output parser refused: argv byte cap exceeded"
         else pure ()
  -- Bounded before splitting: a valid batch is exactly
  -- sum(67 + pathBytes) bytes (64 hex + space + '*' + path + NUL per
  -- record), so anything longer refuses without materializing an
  -- unbounded record list from oversized captured output.
  if length raw > sum [67 + length (encodedPathBytes path) | path <- encoded]
    then Left "sha256sum batch output exceeds the expected record bytes"
    else pure ()
  records <- splitRecords raw
  if length records /= length encoded
    then Left "sha256sum batch output has the wrong record count"
    else sequence (zipWith checkRecord encoded records)
  where
    checkRecord expected record =
      let (hashBytes, suffix) = splitAt 64 record
          digest = map byteChar hashBytes
          expectedSuffix = [ascii ' ', ascii '*'] ++ encodedPathBytes expected
      in if length hashBytes /= 64 || not (validDigest digest)
         then Left "sha256sum batch output contains a malformed digest"
         else if suffix /= expectedSuffix
              then Left ("sha256sum batch output path/order mismatch for "
                         ++ encodedPathText expected)
              else Right digest

encodePaths :: [FilePath] -> Either String [EncodedPath]
encodePaths paths = concat <$> planEncodedPaths paths

-- | Pure bounded planning seam. It examines no more than one path beyond the
-- count cap, examines at most 32 KiB of characters in any one path, and only
-- retains validated chunks within the aggregate 1 MiB byte cap.
planDigestBatches :: [FilePath] -> Either String [[FilePath]]
planDigestBatches paths =
  map (map encodedPathText) <$> planEncodedPaths paths

-- | Exact stdout cap required for one bounded invocation. This is exported
-- for boundary checks and for callers that need to report the capture budget.
batchOutputCap :: [FilePath] -> Either String Int
batchOutputCap paths = do
  encoded <- encodePaths paths
  if length encoded > maxBatchPaths
     || sum [length (encodedPathBytes path) + 1 | path <- encoded] > maxBatchPathBytes
    then Left "sha256sum batch refused: output-cap request exceeds one batch"
    else Right (sum (map (length . encodedPathBytes) encoded) + 67 * length encoded)

planEncodedPaths :: [FilePath] -> Either String [[EncodedPath]]
planEncodedPaths = go 0 0 [] 0 0 []
  where
    go _ _ current _ _ chunks [] =
      let allChunks = if null current then chunks else current : chunks
      in Right (map reverse (reverse allChunks))
    go totalCount totalBytes current count chunkBytes chunks (path : rest)
      | totalCount >= maxTotalPaths =
          Left "sha256sum batch refused: too many requested paths"
      | otherwise = do
          encoded <- encodeOne path
          let pathSize = length (encodedPathBytes encoded) + 1
          if totalBytes + pathSize > maxTotalPathBytes
            then Left "sha256sum batch refused: total path bytes exceed 1 MiB"
            else if count == maxBatchPaths || chunkBytes + pathSize > maxBatchPathBytes
                 then go (totalCount + 1) (totalBytes + pathSize)
                   [encoded] 1 pathSize (current : chunks) rest
                 else go (totalCount + 1) (totalBytes + pathSize)
                   (encoded : current) (count + 1) (chunkBytes + pathSize) chunks rest

    encodeOne path
      | null path = Left "sha256sum batch refused: empty path"
      | path == "-" = Left "sha256sum batch refused: '-' names standard input; use ./- or an absolute filename"
      | otherwise =
          let bounded = take maxBatchPathBytes path
          in if length bounded == maxBatchPathBytes
             then Left "sha256sum batch refused: one path exceeds the argv byte cap"
             else if '\0' `elem` bounded
                  then Left "sha256sum batch refused: NUL in path"
                  else let raw = TextEncoding.encodeUtf8 (Text.pack bounded)
                       in case TextEncoding.decodeUtf8' raw of
                         Right decoded | Text.unpack decoded == bounded ->
                           let bytes = ByteString.unpack raw
                           in if length bytes + 1 > maxBatchPathBytes
                              then Left "sha256sum batch refused: one path exceeds the argv byte cap"
                              else Right (EncodedPath bounded bytes)
                         _ -> Left "sha256sum batch refused: path is not losslessly UTF-8 encodable"

splitRecords :: [Word8] -> Either String [[Word8]]
splitRecords [] = Right []
splitRecords raw = case break (== 0) raw of
  (_, []) -> Left "sha256sum batch output has an unterminated record"
  (record, _ : rest) -> (record :) <$> splitRecords rest

-- B3: range dispatch instead of an 'elem' scan over the hex
-- spelling per digest character. See Note [B3 Native Driver Remaining Perf].
validDigest :: String -> Bool
validDigest digest = length digest == 64 && all isHexLower digest
  where
    isHexLower c =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

byteChar :: Word8 -> Char
byteChar = toEnum . fromIntegral

ascii :: Char -> Word8
ascii = fromIntegral . fromEnum
