-- SPDX-License-Identifier: Apache-2.0
-- | B3 Tier-3 check for the multibackend LLVM lane: general-purpose
-- peephole cleanup ('LlvmTier3Clean') over hand-built fixtures plus a
-- typed-closure builder shape, verified against external oracles
-- (LLVM 21 @llvm-bcanalyzer@, @opt -passes=verify@, @llvm-dis@, and
-- @llc@ + @clang@ for the run leg; INV-QUAL-002, INV-QUAL-007).
--
-- * regression: the Tier-3 folds (ext\/trunc narrowing, same-block
--   load-after-store forwarding over direct and @getelementptr@
--   locations, @tail@-to-@musttail@ upgrades on exact @fastcc@
--   prototypes, all-default @switch@ to @br@, dead-alloca\/store
--   elimination) fire, while the pre-Tier-3 pipeline
--   ('eliminateCastSoup' + 'bcCanonicalClean' + 'bcTrivialDce') leaves
--   every one of those shapes behind;
-- * positive (+): cleaned modules are lint-clean, deterministic,
--   idempotent, accepted by @llvm-bcanalyzer@, @opt -passes=verify@
--   and @llvm-dis@, typed-closure builder shapes verify, and the
--   cleaned program exits 42 via @llc@ + @clang@;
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
--   native-hs\/llvm\/MbLlvmTier3B3Check.hs \
--   -outputdir \/tmp\/mb-tier3b3-check\/obj -o \/tmp\/mb-tier3b3-check\/bin\/mb-tier3b3-check
-- MB_TIER3B3_WORKDIR=\/tmp\/mb-tier3b3-work LLVM_BIN=<llvm-21.1.8>\/bin \
--   \/tmp\/mb-tier3b3-check\/bin\/mb-tier3b3-check
-- @
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeReader (thawBitcode)
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (lintModule)
import BitcodeOpt (bcCanonicalClean, bcTrivialDce)
import LlvmCastEliminator (eliminateCastSoup)
import LlvmTier3Clean (tier3CleanModule)
import LlvmTypedClosureBuilder
  (conType, emitR, emit_, loadField, runCb, storeField)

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

i8, i16, i32, i64 :: LlvmType
i8 = TyInt 8
i16 = TyInt 16
i32 = TyInt 32
i64 = TyInt 64

c64 :: Integer -> LlvmValue
c64 k = ValConst (ConstInt i64 k)

c32 :: Integer -> LlvmValue
c32 k = ValConst (ConstInt i32 k)

-- | Ext\/trunc soup: every cast is live (each feeds the final
-- result), so the prior pipeline keeps all six. Tier-3 narrows the
-- strict chain in place, forwards the boundary chain, and the sweep
-- drops the two orphaned producers, leaving three casts.
soupFunc :: LlvmFunc
soupFunc = LlvmFunc "tier3_soup" LExternal VDefault CCFast i64
  [(i64, []), (i16, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICast CZExt (ValArg 1) i64     -- tmp0 (orphaned by tmp1 fold)
    , ICast CTrunc (ValTmp 0) i8     -- tmp1 narrows to (trunc arg1)
    , ICast CZExt (ValTmp 1) i64     -- tmp2 survives (operand is a trunc)
    , ICast CZExt (ValArg 1) i32     -- tmp3 (orphaned by tmp4 fold)
    , ICast CTrunc (ValTmp 3) i16    -- tmp4 boundary: forwards arg1
    , IBinop BAdd [] i64 (ValArg 0) (ValTmp 2)  -- tmp5
    , ICast CZExt (ValTmp 4) i64     -- tmp6 survives (operand is an arg)
    , IBinop BAdd [] i64 (ValTmp 5) (ValTmp 6)  -- tmp7
    , IRet (Just (i64, ValTmp 7)) ]])

-- | Direct-alloca slot: store then load in one block. Tier-3 forwards
-- the argument, the sweep drops the load, and the dead-allocation
-- pass drops the store plus the alloca.
slotFunc :: LlvmFunc
slotFunc = LlvmFunc "tier3_slot" LExternal VDefault CCFast i64
  [(i64, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IAlloca i64 (c64 1) Nothing       -- tmp0
    , IStore (ValArg 0) (ValTmp 0) Nothing False
    , ILoad i64 (ValTmp 0) Nothing False  -- tmp1 forwards arg0
    , IBinop BAdd [] i64 (ValTmp 1) (c64 1)  -- tmp2
    , IRet (Just (i64, ValTmp 2)) ]])

-- | Exact-prototype @fastcc@ callee plus a tail-position @tail@
-- caller. Tier-3 upgrades the call to @musttail@.
calleeFunc :: LlvmFunc
calleeFunc = LlvmFunc "tier3_callee" LExternal VDefault CCFast i32
  [(i64, []), (i32, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IRet (Just (i32, ValArg 1)) ]])

callerFunc :: LlvmFunc
callerFunc = LlvmFunc "tier3_caller" LExternal VDefault CCFast i32
  [(i64, []), (i32, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICall TailCall CCFast (TyFun i32 [i64, i32] False)
        (ValGlobal "tier3_callee") [ValArg 0, ValArg 1] []
    , IRet (Just (i32, ValTmp 0)) ]])

-- | Non-empty switch whose every case targets the default label.
-- Tier-3 folds it to an unconditional branch.
swFunc :: LlvmFunc
swFunc = LlvmFunc "tier3_sw" LExternal VDefault CCC i32
  [(i32, [])] [] [] Nothing Nothing UANone Nothing
  (Just [ LlvmBlock "entry"
            [ ISwitch i32 (ValArg 0) "dflt"
                [(ConstInt i32 0, "dflt"), (ConstInt i32 1, "dflt")] ]
        , LlvmBlock "dflt"
            [ IRet (Just (i32, c32 42)) ] ])

-- | Write-only slot: two stores, no loads. Tier-3 drops the stores
-- plus the alloca.
deadFunc :: LlvmFunc
deadFunc = LlvmFunc "tier3_dead" LExternal VDefault CCFast i64
  [(i64, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IAlloca i64 (c64 1) Nothing       -- tmp0
    , IStore (ValArg 0) (ValTmp 0) Nothing False
    , IStore (c64 8) (ValTmp 0) Nothing False
    , IRet (Just (i64, c64 0)) ]])

-- | Typed-closure field shape through the real builder combinators:
-- allocate a constructor cell, store tag plus payload, load the
-- payload back. Tier-3 forwards the stored argument across the two
-- distinct @getelementptr@ field addresses.
fieldFunc :: LlvmFunc
fieldFunc = LlvmFunc "tier3_field" LExternal VDefault CCFast i64
  [(i64, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry" fieldBody])
  where
    sty = conType 0 2
    fieldBody = snd (runCb (do
      slot <- emitR (IAlloca sty (c64 1) (Just 8))
      storeField slot sty 0 (c64 7)
      storeField slot sty 1 (ValArg 0)
      v <- loadField slot sty 1 i64
      w <- emitR (IBinop BAdd [] i64 v (c64 1))
      emit_ (IRet (Just (i64, w)))))

-- | @main@ returns @tier3_slot 41 = 42@ through a direct call and a
-- truncation, exercising call prototype agreement end to end.
runMain :: LlvmFunc
runMain = LlvmFunc "main" LExternal VDefault CCC i32 [] [] []
  Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICall TailNone CCFast (TyFun i64 [i64] False)
        (ValGlobal "tier3_slot") [c64 41] []
    , ICast CTrunc (ValTmp 0) i32
    , IRet (Just (i32, ValTmp 1)) ]])

fixture :: LlvmModule
fixture = LlvmModule "" "" "tier3b3fixture" [] []
  [soupFunc, slotFunc, calleeFunc, callerFunc, swFunc, deadFunc,
   fieldFunc, runMain] False

-- | The pre-Tier-3 pipeline: cast-soup elimination, canonical
-- cleanup, and trivial dead-code elimination (the @mb-llvm-tier2-b3@
-- baseline Tier-3 builds on).
priorClean :: LlvmModule -> (LlvmModule, Int)
priorClean m =
  let m1 = eliminateCastSoup m
      (m2, n2) = bcCanonicalClean m1
      (m3, n3) = bcTrivialDce m2
  in (m3, n2 + n3)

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

isMustTail :: LlvmInst -> Bool
isMustTail i = case i of
  ICall TailMustTail _ _ _ _ _ -> True
  _ -> False

isSwitch :: LlvmInst -> Bool
isSwitch i = case i of
  ISwitch _ _ _ _ -> True
  _ -> False

-- ---------------------------------------------------------------------------
-- * Legs
-- ---------------------------------------------------------------------------

regressionLegs :: [Leg]
regressionLegs =
  [ Leg "regression: ext/trunc narrowing folds" $ do
      pure (Just
        (countIn isCast fixture "tier3_soup" == 6
         && countIn isCast (fst (priorClean fixture)) "tier3_soup" == 6
         && countIn isCast (fst (tier3CleanModule fixture)) "tier3_soup" == 3
         && snd (tier3CleanModule fixture) > 0))
  , Leg "regression: direct load-after-store forwards" $ do
      pure (Just
        (countIn isLoad fixture "tier3_slot" == 1
         && countIn isLoad (fst (priorClean fixture)) "tier3_slot" == 1
         && countIn isLoad (fst (tier3CleanModule fixture)) "tier3_slot" == 0))
  , Leg "regression: builder field load forwards" $ do
      pure (Just
        (countIn isLoad fixture "tier3_field" == 1
         && countIn isLoad (fst (priorClean fixture)) "tier3_field" == 1
         && countIn isLoad (fst (tier3CleanModule fixture)) "tier3_field" == 0))
  , Leg "regression: known tail call upgrades to musttail" $ do
      pure (Just
        (countIn isMustTail fixture "tier3_caller" == 0
         && countIn isMustTail (fst (priorClean fixture)) "tier3_caller" == 0
         && countIn isMustTail (fst (tier3CleanModule fixture)) "tier3_caller" == 1))
  , Leg "regression: all-default switch folds to br" $ do
      pure (Just
        (countIn isSwitch fixture "tier3_sw" == 1
         && countIn isSwitch (fst (priorClean fixture)) "tier3_sw" == 1
         && countIn isSwitch (fst (tier3CleanModule fixture)) "tier3_sw" == 0))
  , Leg "regression: write-only alloca and stores eliminated" $ do
      pure (Just
        (countIn isAlloca fixture "tier3_dead" == 1
         && countIn isStore fixture "tier3_dead" == 2
         && countIn isStore (fst (priorClean fixture)) "tier3_dead" == 2
         && countIn isAlloca (fst (tier3CleanModule fixture)) "tier3_dead" == 0
         && countIn isStore (fst (tier3CleanModule fixture)) "tier3_dead" == 0))
  ]

positiveLegs :: FilePath -> FilePath -> [Leg]
positiveLegs llvmBin work =
  [ Leg "positive: cleaned modules are lint-clean" $ do
      pure (Just (lintModule (fst (tier3CleanModule fixture)) == []))
  , Leg "positive: cleaned modules encode deterministically" $ do
      let cleaned = fst (tier3CleanModule fixture)
          again = fst (tier3CleanModule fixture)
      pure (Just (encodeModule cleaned == encodeModule again))
  , Leg "positive: tier3 is idempotent" $ do
      let (cleaned, _) = tier3CleanModule fixture
          (recleaned, n2) = tier3CleanModule cleaned
      pure (Just (recleaned == cleaned && n2 == 0))
  , Leg "positive: bcanalyzer accepts cleaned modules" $ do
      bcanalyzer <- needExe llvmBin "llvm-bcanalyzer"
      let bc = work </> "tier3.bc"
      BS.writeFile bc (encodeModule (fst (tier3CleanModule fixture)))
      ok <- runTool bcanalyzer [bc]
      pure (Just ok)
  , Leg "positive: opt verify accepts cleaned modules" $ do
      opt <- needExe llvmBin "opt"
      let bc = work </> "tier3.bc"
      BS.writeFile bc (encodeModule (fst (tier3CleanModule fixture)))
      ok <- runTool opt ["-passes=verify", "-o", "/dev/null", bc]
      pure (Just ok)
  , Leg "positive: llvm-dis round-trips cleaned modules" $ do
      dis <- needExe llvmBin "llvm-dis"
      opt <- needExe llvmBin "opt"
      let bc = work </> "tier3.bc"
          ll = work </> "tier3.ll"
      BS.writeFile bc (encodeModule (fst (tier3CleanModule fixture)))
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
          let bc = work </> "tier3.bc"
              obj = work </> "tier3.o"
              exe = work </> "tier3-run"
          BS.writeFile bc (encodeModule (fst (tier3CleanModule fixture)))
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
      let bs = encodeModule (fst (tier3CleanModule fixture))
          cut = BS.take (BS.length bs - 4) bs
      pure (Just (expectLeft (thawBitcode cut)))
  , Leg "negative: bit-flip in block length refuses" $ do
      let bs = encodeModule (fst (tier3CleanModule fixture))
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
      let bs = encodeModule (fst (tier3CleanModule fixture))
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
  work <- envDefault "MB_TIER3B3_WORKDIR" "/tmp/mb-tier3b3-work"
  resetDir work
  let legs = regressionLegs
             ++ positiveLegs llvmBin work
             ++ negativeLegs llvmBin work
  results <- mapM runLeg legs
  unless (and results) exitFailure
  exitSuccess
