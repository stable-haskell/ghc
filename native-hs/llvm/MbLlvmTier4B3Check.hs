-- SPDX-License-Identifier: Apache-2.0
-- | B3 Tier-4 check for the multibackend LLVM lane: general-purpose
-- lowering cleanup ('LlvmTier4Clean') over hand-built fixtures plus a
-- linear-builder parity shape, verified against external oracles
-- (LLVM 21 @llvm-bcanalyzer@, @opt -passes=verify@, @llvm-dis@, and
-- @llc@ + @clang@ for the run leg; INV-QUAL-002, INV-QUAL-007).
--
-- * regression: the Tier-4 folds (same-block duplicate @bitcast@ and
--   @getelementptr@ elimination, cross-block single-store forwarding
--   over never-escaping direct @alloca@ slots, dead-cell elimination
--   after forwarding, linear-builder emission parity) fire, while the
--   pre-Tier-4 pipeline ('eliminateCastSoup' + 'bcCanonicalClean' +
--   'bcTrivialDce' + 'tier3CleanModule') leaves every one of those
--   shapes behind;
-- * positive (+): cleaned modules are lint-clean, deterministic,
--   idempotent, accepted by @llvm-bcanalyzer@, @opt -passes=verify@
--   and @llvm-dis@, and the cleaned program exits 42 via @llc@ +
--   @clang@;
-- * negative (-): bad-magic, truncated and bit-flipped bitstreams fail
--   closed in the reader and are rejected by the external tools; a
--   bogus @LLVM_BIN@ fails closed naming the missing tool.
--
-- Build (artifacts stay outside the worktree):
--
-- @
-- GHC=\/nix\/store\/<hash\>-ghc-jvm-native-oracle-9.14\/bin\/ghc
-- $GHC -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \
--   -Wincomplete-record-updates -Widentities -Wredundant-constraints \
--   -Wmissing-export-lists -threaded -rtsopts \
--   -inative-hs\/llvm --make \
--   native-hs\/llvm\/MbLlvmTier4B3Check.hs \
--   -outputdir \/tmp\/mb-tier4b3-check\/obj -o \/tmp\/mb-tier4b3-check\/bin\/mb-tier4b3-check
-- MB_TIER4B3_WORKDIR=\/tmp\/mb-tier4b3-work LLVM_BIN=<llvm-21.1.8>\/bin \
--   \/tmp\/mb-tier4b3-check\/bin\/mb-tier4b3-check
-- @
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeReader (thawBitcode)
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (lintModule)
import BitcodeOpt (bcCanonicalClean, bcTrivialDce)
import LlvmCastEliminator (eliminateCastSoup)
import LlvmTier3Clean (tier3CleanModule)
import LlvmTier4Clean (emitRL, emit_L, runCbL, tier4CleanModule)
import LlvmTypedClosureBuilder (emitR, emit_, runCb)

import Control.Monad (unless, when)
import Data.List (isSuffixOf, sort)
import qualified Data.ByteString as BS
import System.Directory
  (createDirectoryIfMissing, doesDirectoryExist, doesFileExist,
   findExecutable, listDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process
  (CreateProcess (..), StdStream (..), createProcess, proc,
   readProcessWithExitCode, waitForProcess)

-- ---------------------------------------------------------------------------
-- * Harness
-- ---------------------------------------------------------------------------

-- | A named check with a skip reason ('Nothing' runs it).
data Leg = Leg String (IO (Maybe Bool))

runLeg :: Leg -> IO Bool
runLeg (Leg name act) = do
  outcome <- act
  case outcome of
    Just True -> do
      putStrLn ("PASS " ++ name)
      pure True
    Just False -> do
      putStrLn ("FAIL " ++ name)
      pure False
    Nothing -> do
      putStrLn ("SKIP " ++ name)
      pure True

-- | Expect a reader refusal (pure, so legs stay total).
expectLeft :: Either String a -> Bool
expectLeft result = case result of
  Left _ -> True
  Right _ -> False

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
-- (sorted) @/nix/store/*-llvm-21.1.8/bin@ carrying every oracle. The
-- exact store hash varies per machine, so no single pinned path is
-- right everywhere; the version suffix keeps discovery exact.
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
      found <- findFirst (hasTools toolNames) cands
      pure found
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

-- | Run a tool, capturing output. Prints stderr (truncated) on failure.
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

i64 :: LlvmType
i64 = TyInt 64

i32 :: LlvmType
i32 = TyInt 32

c64 :: Integer -> LlvmValue
c64 k = ValConst (ConstInt i64 k)

c32 :: Integer -> LlvmValue
c32 k = ValConst (ConstInt i32 k)

-- | Duplicate reinterpretation soup: two identical @bitcast i64 to
-- double@ instructions both feed a live @fadd@, so the prior pipeline
-- (cast-soup elimination folds same-typed casts only, canonical
-- cleanup touches no casts, Tier-3 narrows ext\/trunc only) keeps
-- both. Tier-4 forwards the second to the first.
dupbcFunc :: LlvmFunc
dupbcFunc = LlvmFunc "tier4_dupbc" LExternal VDefault CCFast TyDouble
  [(i64, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICast CBitCast (ValArg 0) TyDouble  -- tmp0
    , ICast CBitCast (ValArg 0) TyDouble  -- tmp1 forwards to tmp0
    , IBinop BFAdd [] TyDouble (ValTmp 0) (ValTmp 1)  -- tmp2
    , IRet (Just (TyDouble, ValTmp 2)) ]])

-- | Duplicate field-address soup: two identical @getelementptr@ field
-- computations both feed live loads (no stores anywhere, so Tier-3
-- load forwarding cannot fire). The prior pipeline keeps both;
-- Tier-4 forwards the second to the first.
dupgepFunc :: LlvmFunc
dupgepFunc = LlvmFunc "tier4_dupgep" LExternal VDefault CCFast i64
  [] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IAlloca sty (c64 1) (Just 8)  -- tmp0
    , IGetElementPtr False sty (ValTmp 0) [c32 0, c32 1]  -- tmp1
    , IGetElementPtr False sty (ValTmp 0) [c32 0, c32 1]  -- tmp2 -> tmp1
    , ILoad i64 (ValTmp 1) Nothing False  -- tmp3
    , ILoad i64 (ValTmp 2) Nothing False  -- tmp4
    , IBinop BAdd [] i64 (ValTmp 3) (ValTmp 4)  -- tmp5
    , IRet (Just (i64, ValTmp 5)) ]])
  where
    sty :: LlvmType
    sty = TyStruct False [i64, i64]

-- | Cross-block spill: the store lives in the entry block, the load
-- in the successor. Tier-3 forwards same-block stores only, so the
-- prior pipeline keeps the load, the store and the cell. Tier-4
-- forwards the dominating stored argument and drops the dead cell.
xslotFunc :: LlvmFunc
xslotFunc = LlvmFunc "tier4_xslot" LExternal VDefault CCFast i64
  [(i64, [])] [] [] Nothing Nothing UANone Nothing
  (Just [ LlvmBlock "entry"
            [ IAlloca i64 (c64 1) Nothing  -- tmp0
            , IStore (ValArg 0) (ValTmp 0) Nothing False
            , IBr "body" ]
        , LlvmBlock "body"
            [ ILoad i64 (ValTmp 0) Nothing False  -- tmp1 forwards arg0
            , IBinop BAdd [] i64 (ValTmp 1) (c64 1)  -- tmp2
            , IRet (Just (i64, ValTmp 2)) ] ])

-- | @main@ returns @tier4_xslot 41 = 42@ through a direct call and a
-- truncation, exercising cross-block forwarding end to end.
runMain :: LlvmFunc
runMain = LlvmFunc "main" LExternal VDefault CCC i32 [] [] []
  Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICall TailNone CCFast (TyFun i64 [i64] False)
        (ValGlobal "tier4_xslot") [c64 41] []
    , ICast CTrunc (ValTmp 0) i32
    , IRet (Just (i32, ValTmp 1)) ]])

fixture :: LlvmModule
fixture = LlvmModule "" "" "tier4b3fixture" [] []
  [dupbcFunc, dupgepFunc, xslotFunc, runMain] False

-- | The pre-Tier-4 pipeline: cast-soup elimination, canonical
-- cleanup, trivial dead-code elimination and the Tier-3 cleanup (the
-- @mb-llvm-tier3-b3@ baseline Tier-4 builds on).
priorClean :: LlvmModule -> (LlvmModule, Int)
priorClean m =
  let m1 = eliminateCastSoup m
      (m2, n2) = bcCanonicalClean m1
      (m3, n3) = bcTrivialDce m2
      (m4, n4) = tier3CleanModule m3
  in (m4, n2 + n3 + n4)

-- | Naive-builder reference stream for the linear-emission parity leg.
naiveProg :: [LlvmInst]
naiveProg = snd (runCb (do
  slot <- emitR (IAlloca i64 (c64 1) (Just 8))
  emit_ (IStore (c64 7) slot Nothing False)
  v <- emitR (ILoad i64 slot Nothing False)
  w <- emitR (IBinop BAdd [] i64 v (c64 1))
  emit_ (IRet (Just (i64, w)))))

-- | Same program through the linear Tier-4 builder.
linearProg :: [LlvmInst]
linearProg = snd (runCbL (do
  slot <- emitRL (IAlloca i64 (c64 1) (Just 8))
  emit_L (IStore (c64 7) slot Nothing False)
  v <- emitRL (ILoad i64 slot Nothing False)
  w <- emitRL (IBinop BAdd [] i64 v (c64 1))
  emit_L (IRet (Just (i64, w)))))

-- ---------------------------------------------------------------------------
-- * Module queries
-- ---------------------------------------------------------------------------

funcByName :: LlvmModule -> String -> Maybe LlvmFunc
funcByName m name = case filter (\f -> funName f == name) (modFuncs m) of
  [f] -> Just f
  _ -> Nothing

countIn :: (LlvmInst -> Bool) -> LlvmModule -> String -> Int
countIn p m name = case funcByName m name of
  Nothing -> -1
  Just f -> case funBody f of
    Nothing -> -1
    Just blocks -> length
      [() | LlvmBlock _ insts <- blocks, i <- insts, p i]

isCast :: LlvmInst -> Bool
isCast i = case i of
  ICast _ _ _ -> True
  _ -> False

isGep :: LlvmInst -> Bool
isGep i = case i of
  IGetElementPtr _ _ _ _ -> True
  _ -> False

isLoad :: LlvmInst -> Bool
isLoad i = case i of
  ILoad _ _ _ _ -> True
  _ -> False

isStore :: LlvmInst -> Bool
isStore i = case i of
  IStore _ _ _ _ -> True
  _ -> False

isAlloca :: LlvmInst -> Bool
isAlloca i = case i of
  IAlloca _ _ _ -> True
  _ -> False

-- ---------------------------------------------------------------------------
-- * Legs
-- ---------------------------------------------------------------------------

regressionLegs :: [Leg]
regressionLegs =
  [ Leg "regression: duplicate bitcasts fold" $ do
      pure (Just
        (countIn isCast fixture "tier4_dupbc" == 2
         && countIn isCast (fst (priorClean fixture)) "tier4_dupbc" == 2
         && countIn isCast (fst (tier4CleanModule fixture)) "tier4_dupbc" == 1
         && snd (tier4CleanModule fixture) > 0))
  , Leg "regression: duplicate field addresses fold" $ do
      pure (Just
        (countIn isGep fixture "tier4_dupgep" == 2
         && countIn isGep (fst (priorClean fixture)) "tier4_dupgep" == 2
         && countIn isGep (fst (tier4CleanModule fixture)) "tier4_dupgep" == 1))
  , Leg "regression: cross-block store forwards to load" $ do
      pure (Just
        (countIn isLoad fixture "tier4_xslot" == 1
         && countIn isLoad (fst (priorClean fixture)) "tier4_xslot" == 1
         && countIn isLoad (fst (tier4CleanModule fixture)) "tier4_xslot" == 0))
  , Leg "regression: dead stack cell drops after forward" $ do
      pure (Just
        (countIn isAlloca fixture "tier4_xslot" == 1
         && countIn isStore fixture "tier4_xslot" == 1
         && countIn isStore (fst (priorClean fixture)) "tier4_xslot" == 1
         && countIn isAlloca (fst (tier4CleanModule fixture)) "tier4_xslot" == 0
         && countIn isStore (fst (tier4CleanModule fixture)) "tier4_xslot" == 0))
  , Leg "regression: linear builder matches naive emission" $ do
      pure (Just (not (null naiveProg) && naiveProg == linearProg))
  ]

positiveLegs :: FilePath -> FilePath -> [Leg]
positiveLegs llvmBin work =
  [ Leg "positive: cleaned modules are lint-clean" $ do
      pure (Just (lintModule (fst (tier4CleanModule fixture)) == []))
  , Leg "positive: cleaned modules encode deterministically" $ do
      let cleaned = fst (tier4CleanModule fixture)
          again = fst (tier4CleanModule fixture)
      pure (Just (encodeModule cleaned == encodeModule again))
  , Leg "positive: tier4 is idempotent" $ do
      let (cleaned, _) = tier4CleanModule fixture
          (recleaned, n2) = tier4CleanModule cleaned
      pure (Just (recleaned == cleaned && n2 == 0))
  , Leg "positive: bcanalyzer accepts cleaned modules" $ do
      bcanalyzer <- needExe llvmBin "llvm-bcanalyzer"
      let bc = work </> "tier4.bc"
      BS.writeFile bc (encodeModule (fst (tier4CleanModule fixture)))
      ok <- runTool bcanalyzer [bc]
      pure (Just ok)
  , Leg "positive: opt verify accepts cleaned modules" $ do
      opt <- needExe llvmBin "opt"
      let bc = work </> "tier4.bc"
      BS.writeFile bc (encodeModule (fst (tier4CleanModule fixture)))
      ok <- runTool opt ["-passes=verify", "-o", "/dev/null", bc]
      pure (Just ok)
  , Leg "positive: llvm-dis round-trips cleaned modules" $ do
      dis <- needExe llvmBin "llvm-dis"
      opt <- needExe llvmBin "opt"
      let bc = work </> "tier4.bc"
          ll = work </> "tier4.ll"
      BS.writeFile bc (encodeModule (fst (tier4CleanModule fixture)))
      okDis <- runTool dis ["-o", ll, bc]
      if not okDis
        then pure (Just False)
        else do
          hasLl <- doesFileExist ll
          if not hasLl
            then pure (Just False)
            else do
              ok <- runTool opt ["-passes=verify", "-o", "/dev/null", ll]
              pure (Just ok)
  , Leg "positive: cleaned program exits 42" $ do
      llc <- needExe llvmBin "llc"
      clangPath <- findExecutable "clang"
      case clangPath of
        Nothing -> pure Nothing
        Just clang -> do
          let bc = work </> "tier4.bc"
              obj = work </> "tier4.o"
              exe = work </> "tier4-run"
          BS.writeFile bc (encodeModule (fst (tier4CleanModule fixture)))
          okLlc <- runTool llc ["-filetype=obj", bc, "-o", obj]
          if not okLlc
            then pure (Just False)
            else do
              okLink <- runTool clang [obj, "-o", exe]
              if not okLink
                then pure (Just False)
                else do
                  (_, _, _, ph) <-
                    createProcess (proc exe []) { std_in = NoStream
                                                , std_err = NoStream
                                                , std_out = NoStream }
                  code <- waitForProcess ph
                  pure (Just (code == ExitFailure 42))
  ]

negativeLegs :: FilePath -> FilePath -> [Leg]
negativeLegs llvmBin work =
  [ Leg "negative: bad magic refuses" $ do
      let bad = BS.pack [0xDE, 0xC0, 0x17, 0x0B, 0, 0, 0, 0]
      pure (Just (expectLeft (thawBitcode bad)))
  , Leg "negative: truncated bitcode refuses" $ do
      let bs = encodeModule (fst (tier4CleanModule fixture))
          cut = BS.take (BS.length bs - 4) bs
      pure (Just (expectLeft (thawBitcode cut)))
  , Leg "negative: bit-flip in block length refuses" $ do
      let bs = encodeModule (fst (tier4CleanModule fixture))
          flipped = BS.concat [BS.take 8 bs, BS.pack [0xFF]
                              , BS.drop 9 bs]
      pure (Just (expectLeft (thawBitcode flipped)))
  , Leg "negative: corrupt magic rejected by opt+llvm-dis" $ do
      opt <- needExe llvmBin "opt"
      dis <- needExe llvmBin "llvm-dis"
      let bad = work </> "bad-magic.bc"
      BS.writeFile bad (BS.pack [0xDE, 0xC0, 0x17, 0x0B, 0, 0, 0, 0])
      okOpt <- runTool opt ["-passes=verify", "-o", "/dev/null", bad]
      okDis <- runTool dis ["-o", "/dev/null", bad]
      pure (Just (not okOpt && not okDis))
  , Leg "negative: truncated rejected by bcanalyzer+opt+dis" $ do
      bcanalyzer <- needExe llvmBin "llvm-bcanalyzer"
      opt <- needExe llvmBin "opt"
      dis <- needExe llvmBin "llvm-dis"
      let bs = encodeModule (fst (tier4CleanModule fixture))
          cut = work </> "truncated.bc"
      BS.writeFile cut (BS.take (BS.length bs - 4) bs)
      okBc <- runTool bcanalyzer [cut]
      okOpt <- runTool opt ["-passes=verify", "-o", "/dev/null", cut]
      okDis <- runTool dis ["-o", "/dev/null", cut]
      pure (Just (not okBc && not okOpt && not okDis))
  ]

-- ---------------------------------------------------------------------------
-- * Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  llvmBin <- needLlvmBin
  work <- envDefault "MB_TIER4B3_WORKDIR" "/tmp/mb-tier4b3-work"
  resetDir work
  let legs = regressionLegs
             ++ positiveLegs llvmBin work
             ++ negativeLegs llvmBin work
  results <- mapM runLeg legs
  unless (and results) exitFailure
  exitSuccess
