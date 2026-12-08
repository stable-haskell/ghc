-- SPDX-License-Identifier: Apache-2.0
-- | B3 perf check for the LLVM bitcode emitter\/driver lane:
-- linear-time prototype canonicalization and deterministic bitcode
-- emission over scaled multi-symbol fixtures, verified against
-- external oracles (LLVM 21 @llvm-bcanalyzer@,
-- @opt -passes=verify@, @llvm-dis@; INV-QUAL-002, INV-QUAL-007).
--
-- * regression: placeholder declarations (void\/ccc) canonicalize to
--   the authoritative call-site prototypes on every call site
--   (positive rewrite count), and emission is deterministic (two
--   canonicalizations encode byte-for-byte identically, and
--   thaw\/re-encode is byte-identical);
-- * positive (+): the 4x-scaled fixture runs within a linear budget
--   (time ratio below 8: linear work quadruples, quadratic work
--   would grow ~16x), and the emitted @.bc@ passes
--   @llvm-bcanalyzer@, @opt -passes=verify@ and an @llvm-dis@
--   round-trip;
-- * negative (-): a callconv-clashing module is refused before
--   emission (non-empty 'ProtoConflict', no @.bc@ written), and a
--   truncated @.bc@ is rejected by @opt@; a bogus @LLVM_BIN@ fails
--   closed naming the missing tool dir (exercised by the triad
--   wrapper).
--
-- Build (artifacts stay outside the worktree):
--
-- @
-- GHC=\/nix\/store\/<hash>-ghc-jvm-native-oracle-9.14\/bin\/ghc
-- $GHC -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \\
--   -Wincomplete-record-updates -Widentities -Wredundant-constraints \\
--   -Wmissing-export-lists -threaded -rtsopts \\
--   -inative-hs\/llvm --make \\
--   native-hs\/llvm\/PerfLlvmEmitB3Check.hs \\
--   -outputdir \/tmp\/perf-llvm-emit-b3-check\/obj -o \/tmp\/perf-llvm-emit-b3-check\/bin\/perf-llvm-emit-b3-check
-- PERF_LLVM_EMIT_B3_WORKDIR=\/tmp\/perf-llvm-emit-b3-work LLVM_BIN=<llvm-21.1.8>\/bin \\
--   \/tmp\/perf-llvm-emit-b3-check\/bin\/perf-llvm-emit-b3-check
-- @
{-# LANGUAGE BangPatterns #-}
module Main (main, checksumBytesB3, bestPairB3) where

import LlvmBitcodeAst
import LlvmBitcodeReader (thawBitcode)
import LlvmBitcodeWriter (encodeModule)
import LlvmProtoTable
  ( ProtoConflict (..)
  , canonicalizeModule
  , emptyInterface
  )

import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.List (isSuffixOf, sort)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Directory
  ( createDirectoryIfMissing, doesDirectoryExist, doesFileExist
  , listDirectory, removeDirectoryRecursive
  )
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

-- ---------------------------------------------------------------------------
-- * Harness
-- ---------------------------------------------------------------------------

-- | A named check leg.
data Leg = Leg String (IO Bool)

runLeg :: Leg -> IO Bool
runLeg (Leg name act) = do
  ok <- act
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

-- | Environment override with a pinned default.
envDefault :: String -> String -> IO String
envDefault var def = do
  found <- lookupEnv var
  pure (case found of
    Just value -> value
    Nothing -> def)

-- ---------------------------------------------------------------------------
-- * Tools
-- ---------------------------------------------------------------------------

-- | Discover an LLVM 21 tool dir: @LLVM_BIN@ wins, else the first
-- (sorted) @\/nix\/store\/*-llvm-21.1.8\/bin@ carrying every oracle.
discoverLlvmBin :: IO (Maybe FilePath)
discoverLlvmBin = do
  haveStore <- doesDirectoryExist "/nix/store"
  if not haveStore
    then pure Nothing
    else do
      entries <- listDirectory "/nix/store"
      let cands = sort
            [ "/nix/store" </> entry </> "bin"
            | entry <- entries, "-llvm-21.1.8" `isSuffixOf` entry
            ]
          toolNames = ["llvm-bcanalyzer", "opt", "llvm-dis"]
      findFirst (hasTools toolNames) cands
  where
    hasTools :: [String] -> FilePath -> IO Bool
    hasTools tools dir =
      all id <$> mapM (\t -> doesFileExist (dir </> t)) tools
    findFirst :: (a -> IO Bool) -> [a] -> IO (Maybe a)
    findFirst _ [] = pure Nothing
    findFirst p (x : xs) = do
      ok <- p x
      if ok then pure (Just x) else findFirst p xs

-- | Resolve the oracle tool dir, failing closed with a loud message.
needLlvmBin :: IO FilePath
needLlvmBin = do
  envBin <- lookupEnv "LLVM_BIN"
  case envBin of
    Just dir -> do
      ok <- doesDirectoryExist dir
      if ok
        then pure dir
        else do
          hPutStrLn stderr ("missing tool dir for LLVM_BIN=" ++ dir)
          exitFailure
    Nothing -> do
      found <- discoverLlvmBin
      case found of
        Just dir -> pure dir
        Nothing -> do
          hPutStrLn stderr
            "no LLVM 21 oracle tools: set LLVM_BIN to a *-llvm-21.1.8/bin dir"
          exitFailure

needExe :: FilePath -> String -> IO FilePath
needExe dir tool = do
  let path = dir </> tool
  ok <- doesFileExist path
  if ok
    then pure path
    else do
      hPutStrLn stderr ("missing tool: " ++ path)
      exitFailure

-- | Run a tool, printing truncated stderr on failure.
runTool :: FilePath -> [String] -> IO Bool
runTool cmd args = do
  (code, _out, err) <- readProcessWithExitCode cmd args ""
  case code of
    ExitSuccess -> pure True
    ExitFailure n -> do
      hPutStrLn stderr
        ("command failed (" ++ show n ++ "): " ++ unwords (cmd : args))
      hPutStrLn stderr (take 2000 err)
      pure False

resetDir :: FilePath -> IO ()
resetDir dir = do
  exists <- doesDirectoryExist dir
  when exists (removeDirectoryRecursive dir)
  createDirectoryIfMissing True dir

-- ---------------------------------------------------------------------------
-- * Fixtures
-- ---------------------------------------------------------------------------

-- | The pointer argument every call site passes.
calleeFunc :: LlvmFunc
calleeFunc = LlvmFunc "callee" LExternal VDefault CCC TyPtr
  [] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry" [IRet (Just (TyPtr, ValConst ConstNull))]])

-- | Placeholder declaration spelling for every external: @void ()@,
-- @ccc@. The call sites below use the real @(ptr) -> ptr@ shape, so
-- canonicalization must rewrite every declaration and every call.
placeholderTy :: LlvmType
placeholderTy = TyFun TyVoid [] False

-- | Call-site spelling: @(ptr) -> ptr@, @ccc@.
callTy :: LlvmType
callTy = TyFun TyPtr [TyPtr] False

extDecl :: Int -> Int -> LlvmFunc
extDecl salt i =
  LlvmFunc ("ext_" ++ show salt ++ "_" ++ show i) LExternal VDefault CCC
    TyVoid [] [] [] Nothing Nothing UANone Nothing Nothing

-- | One call to @ext_i@, passing @\@callee@.
extCall :: Int -> Int -> LlvmInst
extCall salt i = ICall TailNone CCC callTy
  (ValGlobal ("ext_" ++ show salt ++ "_" ++ show i)) [ValGlobal "callee"] []

-- | Caller blocks: at most 'perBlock' calls per block, chained with
-- branches, ending in @ret void@. Block count grows with the symbol
-- count, so encoding work scales with the fixture.
callerBlocks :: Int -> Int -> Int -> [LlvmBlock]
callerBlocks salt nCalls perBlock = go 0 [0 .. nCalls - 1]
  where
    go :: Int -> [Int] -> [LlvmBlock]
    go _ [] = [LlvmBlock retName [IRet Nothing]]
    go blk is =
      let (here, rest) = splitAt perBlock is
          next = if null rest then retName else "b" ++ show (blk + 1)
      in LlvmBlock ("b" ++ show blk)
           (map (extCall salt) here ++ [IBr next])
           : go (blk + 1) rest
    retName = "ret"

callerFunc :: Int -> Int -> LlvmFunc
callerFunc salt nCalls = LlvmFunc ("caller_" ++ show salt)
  LExternal VDefault CCC TyVoid
  [] [] [] Nothing Nothing UANone Nothing
  (Just (LlvmBlock "entry" [IBr "b0"] : callerBlocks salt nCalls 50))

-- | A module with @n@ placeholder declarations plus @n@ agreeing
-- call sites spread over caller blocks. @salt@ varies every symbol
-- name, so timed trials build textually distinct modules:
-- identical work that GHC cannot share with an already-forced
-- sibling (best-of-three minima stay honest).
protoModule :: Int -> Int -> LlvmModule
protoModule salt n = LlvmModule "" "" "perfemit"
  [] [] (calleeFunc : map (extDecl salt) [0 .. n - 1] ++ [callerFunc salt n])
  False

-- | Calls in a module whose callee type disagrees with the
-- placeholder spelling.
rewrittenCount :: LlvmModule -> Int
rewrittenCount m =
  length
    [ ()
    | f <- modFuncs m, Just blocks <- [funBody f], blk <- blocks
    , ICall _ _ ty (ValGlobal name) _ _ <- blockInsts blk
    , take 4 name == "ext_", ty /= placeholderTy
    ]

-- | A module with an irreconcilable callconv clash on one symbol:
-- @clash@ is called once @ccc@ and once @fastcc@. The table keeps
-- the first-seen convention and reports the clash; the check must
-- refuse to emit it.
clashModule :: LlvmModule
clashModule = LlvmModule "" "" "perfemit-clash"
  [] [] [clashDecl, calleeFunc, clashCaller] False
  where
    clashDecl = LlvmFunc "clash" LExternal VDefault CCC TyVoid
      [] [] [] Nothing Nothing UANone Nothing Nothing
    clashCaller = LlvmFunc "clash_caller" LExternal VDefault CCC TyVoid
      [] [] [] Nothing Nothing UANone Nothing
      (Just [LlvmBlock "entry"
        [ ICall TailNone CCC callTy (ValGlobal "clash") [ValGlobal "callee"] []
        , ICall TailNone CCFast callTy (ValGlobal "clash") [ValGlobal "callee"] []
        , IRet Nothing
        ]])

isCallConvClash :: ProtoConflict -> Bool
isCallConvClash c = "callconv" `elem` pcKinds c

-- ---------------------------------------------------------------------------
-- * Legs
-- ---------------------------------------------------------------------------

-- | Total strict byte checksum: explicit tail recursion with an
-- evaluated accumulator over the unpacked bytes instead of
-- 'BS.foldl''. The accumulation order and arithmetic match exactly.
checksumBytesB3 :: BS.ByteString -> Int
checksumBytesB3 bytes = goChecksum 0 (BS.unpack bytes)
  where
    goChecksum !acc [] = acc
    goChecksum !acc (w : rest) =
      goChecksum (acc * 31 + fromIntegral w) rest

-- | Canonicalize and encode, forcing the whole pipeline: every
-- rewritten call is counted and every output byte is hashed into a
-- checksum, so the measured span covers the real work, not
-- suspensions.
canonEncode :: LlvmModule -> (LlvmModule, Int, Int)
canonEncode modul =
  let (canon, _conflicts) = canonicalizeModule emptyInterface modul
      bytes = encodeModule canon
      nCalls = rewrittenCount canon
      checksum = checksumBytesB3 bytes
  in checksum `seq` nCalls `seq` (canon, nCalls, checksum)

-- | Canonicalize only, forcing the whole table plus every
-- rewritten instruction count, so the measured span covers the
-- optimized prototype-resolution work (encoding is covered
-- untimed by the determinism and oracle legs: the writer is a
-- different lane).
canonOnly :: LlvmModule -> (LlvmModule, Int)
canonOnly modul =
  let (canon, _conflicts) = canonicalizeModule emptyInterface modul
      nCalls = rewrittenCount canon
      nInsts = sum
        [ length (blockInsts blk)
        | f <- modFuncs canon, Just blocks <- [funBody f], blk <- blocks
        ]
  in (nCalls + nInsts) `seq` (canon, nCalls)

-- | Time one canonicalization run. Distinct salt per round (see
-- 'protoModule').
timeTrial :: Int -> Int -> IO Double
timeTrial salt n = do
  start <- getCurrentTime
  let (_canon, nCalls) = canonOnly (protoModule salt n)
  end <- nCalls `seq` getCurrentTime
  pure (realToFrac (diffUTCTime end start))

-- | Total best-of-three: explicit tail recursion with 'min'
-- instead of partial 'minimum' (INV-QUAL-004). Same argument order
-- as the former fold, so results agree bit-for-bit on every input;
-- the empty case is unreachable (three trials always run) and falls
-- back to the bounded @(0, 0)@ seed instead of throwing.
bestPairB3 :: [(Double, Double)] -> (Double, Double)
bestPairB3 [] = (0, 0)
bestPairB3 (p : rest) = goBest p rest
  where
    goBest !best [] = best
    goBest (s, b) ((s', b') : more) =
      goBest (min s s', min b b') more

-- | Best-of-three minima for both fixture sizes with interleaved
-- rounds (small, big, small, big, ...), so a load spike sitting
-- between two size batches cannot masquerade as super- or
-- sub-linear scaling.
timePair :: Int -> Int -> IO (Double, Double)
timePair small big = do
  -- One discarded warmup round absorbs one-time heap growth before
  -- any measured span.
  _ <- trialPair 999
  pairs <- mapM trialPair [1 .. 3 :: Int]
  pure (bestPairB3 pairs)
  where
    trialPair salt = do
      tSmall <- timeTrial salt small
      tBig <- timeTrial (salt + 100) big
      pure (tSmall, tBig)

main :: IO ()
main = do
  args <- getArgs
  workdir <- case args of
    (d : _) -> pure d
    [] -> envDefault "PERF_LLVM_EMIT_B3_WORKDIR" "/tmp/perf-llvm-emit-b3-work"
  resetDir workdir
  llvmBin <- needLlvmBin
  let smallN = 8000
      bigN = 32000
      smallMod = protoModule 0 smallN
      bigMod = protoModule 0 bigN
      (smallCanon, smallFixed, _) = canonEncode smallMod
      (bigCanon, bigFixed, _) = canonEncode bigMod
      smallBytes = encodeModule smallCanon
      bigBytes = encodeModule bigCanon
  results <- mapM runLeg
    [ Leg "regression: placeholders canonicalize to call-site protos" $
        pure (smallFixed == smallN && bigFixed == bigN)
    , Leg "regression: emission is deterministic" $ do
        -- Re-encoding the same canonical module must agree
        -- byte-for-byte, and thaw\/re-encode must round-trip
        -- byte-identically (the pipe filter's identity contract).
        let freshBytes = encodeModule smallCanon
        case thawBitcode smallBytes of
          Left _ -> pure False
          Right m -> pure (freshBytes == smallBytes
            && encodeModule m == smallBytes)
    , Leg "positive: scaling stays linear" $ do
        (tSmall, tBig) <- timePair smallN bigN
        let ratio = if tSmall <= 0 then 1 / 0 else tBig / tSmall
        putStrLn ("scale: small=" ++ show tSmall
          ++ " big=" ++ show tBig ++ " ratio=" ++ show ratio)
        pure (ratio < 8)
    , Leg "positive: bcanalyzer accepts emitted module" $ do
        BS.writeFile (workdir </> "clean.bc") smallBytes
        BS.writeFile (workdir </> "clean-big.bc") bigBytes
        bcanalyzer <- needExe llvmBin "llvm-bcanalyzer"
        ok1 <- runTool bcanalyzer [workdir </> "clean.bc"]
        ok2 <- runTool bcanalyzer [workdir </> "clean-big.bc"]
        pure (ok1 && ok2)
    , Leg "positive: opt verify accepts emitted module" $ do
        opt <- needExe llvmBin "opt"
        ok1 <- runTool opt
          ["-passes=verify", workdir </> "clean.bc", "-disable-output"]
        ok2 <- runTool opt
          ["-passes=verify", workdir </> "clean-big.bc", "-disable-output"]
        pure (ok1 && ok2)
    , Leg "positive: llvm-dis round-trip" $ do
        dis <- needExe llvmBin "llvm-dis"
        ok <- runTool dis
          [workdir </> "clean.bc", "-o", workdir </> "clean.ll"]
        hasLl <- doesFileExist (workdir </> "clean.ll")
        pure (ok && hasLl)
    , Leg "negative: callconv clash refused before emission" $ do
        let (canon, conflicts) = canonicalizeModule emptyInterface clashModule
            clashNames = [pcSymbol c | c <- conflicts, isCallConvClash c]
            emitted = workdir </> "clash.bc"
        alreadyThere <- doesFileExist emitted
        unless (not (null clashNames)) $
          hPutStrLn stderr "expected a callconv ProtoConflict"
        pure (not (null clashNames) && "clash" `elem` clashNames
          && not alreadyThere && length (modFuncs canon) > 0)
    , Leg "negative: truncated bitcode rejected by opt" $ do
        let truncBytes = BS.take (BS.length smallBytes `div` 2) smallBytes
        BS.writeFile (workdir </> "trunc.bc") truncBytes
        opt <- needExe llvmBin "opt"
        (code, _out, _err) <- readProcessWithExitCode opt
          ["-passes=verify", workdir </> "trunc.bc", "-disable-output"] ""
        case code of
          ExitSuccess -> pure False
          ExitFailure _ -> pure True
    ]
  unless (and results) exitFailure
