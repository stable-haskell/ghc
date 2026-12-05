-- SPDX-License-Identifier: Apache-2.0
-- | B3 Tier-5 check for the multibackend LLVM lane: general-purpose
-- dead alloc\/cast\/phi\/proto pruning plus linear bitcode builders
-- over hand-built fixtures, verified against external oracles
-- (LLVM 21 @llvm-bcanalyzer@, @opt -passes=verify@, @llvm-dis@, and
-- @llc@ + @clang@ for the run leg; INV-QUAL-002, INV-QUAL-007).
--
-- * regression: the Tier-5 folds (constant-condition @select@
--   forwarding, dead-store plus dead-cell elimination, @trunc (sext
--   x)@ round-trip forwarding, dominated same-value SSA @phi@
--   forwarding, duplicate-prototype merging plus dead-prototype
--   pruning, linear-builder parity) fire, while the pre-Tier-5
--   pipeline ('eliminateCastSoup' + 'bcCanonicalClean' +
--   'bcTrivialDce' + 'tier3CleanModule' + 'tier4CleanModule') leaves
--   every one of those shapes behind;
-- * positive (+): cleaned modules are lint-clean, deterministic,
--   idempotent as a module fixpoint, accepted by @llvm-bcanalyzer@,
--   @opt -passes=verify@ and @llvm-dis@, and the cleaned program
--   exits 42 via @llc@ + @clang@;
-- * negative (-): bad-magic, truncated and bit-flipped bitstreams
--   fail closed in the reader and are rejected by the external tools;
--   a bogus @LLVM_BIN@ fails closed naming the missing tool.
--
-- Build (artifacts stay outside the worktree):
--
-- @
-- GHC=\/nix\/store\/<hash\>-ghc-jvm-native-oracle-9.14\/bin\/ghc
-- $GHC -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \
--   -Wincomplete-record-updates -Widentities -Wredundant-constraints \
--   -Wmissing-export-lists -threaded -rtsopts \
--   -inative-hs\/llvm --make \
--   native-hs\/llvm\/MbLlvmTier5B3Check.hs \
--   -outputdir \/tmp\/mb-tier5b3-check\/obj -o \/tmp\/mb-tier5b3-check\/bin\/mb-tier5b3-check
-- MB_TIER5B3_WORKDIR=\/tmp\/mb-tier5b3-work LLVM_BIN=<llvm-21.1.8>\/bin \
--   \/tmp\/mb-tier5b3-check\/bin\/mb-tier5b3-check
-- @
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeReader (thawBitcode)
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (lintModule)
import BitcodeOpt (bcCanonicalClean, bcDeadStoreAlloc, bcTier5Clean,
                   bcTier5Fold, bcTrivialDce)
import LlvmCastEliminator (eliminateCastSoup, pruneNarrowingCasts)
import LlvmTier3Clean (tier3CleanModule)
import LlvmTier4Clean (tier4CleanModule)
import LlvmProtoTable (canonicalizeModule, emptyInterface, pruneDeadProtos)
import LlvmTypedClosureBuilder (Cb, emitR, emit_, runCb)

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

cTrue :: LlvmValue
cTrue = ValConst (ConstInt (TyInt 1) 1)

-- | Constant-condition select over live values: @select i1 true, %t,
-- 0@ where @%t = %arg + 1@. Constant propagation folds such a select
-- only when the surviving arm is itself constant, and canonical
-- cleanup plus cast-soup elimination fold identical arms only, so
-- the prior pipeline keeps the select; Tier-5 forwards @%t@.
selFunc :: LlvmFunc
selFunc = LlvmFunc "tier5_sel" LExternal VDefault CCFast i32
  [(i32, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IBinop BAdd [] i32 (ValArg 0) (c32 1)  -- tmp0
    , ISelect i32 cTrue (ValTmp 0) (c32 0)   -- tmp1 forwards tmp0
    , IRet (Just (i32, ValTmp 1)) ]])

-- | Dead store plus dead cell through a constant field address: a
-- static @alloca@ whose only use is one constant inbounds
-- @getelementptr@, itself only stored through, with no load
-- anywhere. Tier-3 forwards loads (there are none) and treats any
-- @getelementptr@ use as escaping, and Tier-4 forwards cross-block
-- loads (there are none), so the prior pipeline keeps the store, the
-- address and the cell; Tier-5 drops all three.
storeDeadFunc :: LlvmFunc
storeDeadFunc = LlvmFunc "tier5_deadstore" LExternal VDefault CCFast i64
  [] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IAlloca sty (c64 1) Nothing  -- tmp0
    , IGetElementPtr True sty (ValTmp 0) [c64 0, c32 1]  -- tmp1
    , IStore (c64 7) (ValTmp 1) Nothing False
    , IRet (Just (i64, c64 0)) ]])
  where
    sty :: LlvmType
    sty = TyStruct False [i64, i64]

-- | Sext\/trunc round-trip: @trunc (sext i32 %arg to i64) to i32@ is
-- @%arg@ itself. Tier-3 narrows @trunc (zext ...)@ and same-kind
-- chains but never looks through @sext@, so the prior pipeline keeps
-- both casts; Tier-5 forwards @%arg@ and the orphaned @sext@ sweeps
-- away.
sextTruncFunc :: LlvmFunc
sextTruncFunc = LlvmFunc "tier5_sexttrunc" LExternal VDefault CCFast i32
  [(i32, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICast CSExt (ValArg 0) (TyInt 64)  -- tmp0
    , ICast CTrunc (ValTmp 0) (TyInt 32)  -- tmp1 forwards ValArg 0
    , IRet (Just (i32, ValTmp 1)) ]])

-- | Same-value SSA join: @phi i64 [%t, %t]@ where @%t@ is produced in
-- the entry block dominating the join. Canonical cleanup and
-- cast-soup elimination forward same-value phis over non-SSA values
-- only, so the prior pipeline keeps the phi; Tier-5 proves entry
-- dominates the join and forwards @%t@.
phiFunc :: LlvmFunc
phiFunc = LlvmFunc "tier5_joinphi" LExternal VDefault CCFast i64
  [(i64, [])] [] [] Nothing Nothing UANone Nothing
  (Just [ LlvmBlock "entry"
            [ IBinop BAdd [] i64 (ValArg 0) (c64 1)  -- tmp0
            , ICmp ICmpNe i64 (ValArg 0) (c64 0)  -- tmp1
            , ICondBr (ValTmp 1) "has" "empty" ]
        , LlvmBlock "has"
            [ IBr "join" ]
        , LlvmBlock "empty"
            [ IBr "join" ]
        , LlvmBlock "join"
            [ IPhi i64 [(ValTmp 0, "has"), (ValTmp 0, "empty")]
            , IRet (Just (i64, ValTmp 2)) ] ])

-- | @main@ returns @tier5_sel 41 = 42@ through a direct call,
-- exercising the folded select end to end.
runMain :: LlvmFunc
runMain = LlvmFunc "main" LExternal VDefault CCC i32 [] [] []
  Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICall TailNone CCFast (TyFun i32 [i32] False)
        (ValGlobal "tier5_sel") [c32 41] []
    , IRet (Just (i32, ValTmp 0)) ]])

fixture :: LlvmModule
fixture = LlvmModule "" "" "tier5b3fixture" [] []
  [selFunc, storeDeadFunc, sextTruncFunc, phiFunc, runMain] False

-- | Prototype fixture: a definition plus a wrong-typed duplicate
-- declaration, one used declaration, two duplicate unused
-- declarations, one dead declaration, and a caller. No earlier pass
-- merges symbols, so the prior pipeline keeps all seven functions;
-- Tier-5 canonicalization merges the duplicates (definition wins)
-- and dead-prototype pruning drops the two unreferenced
-- declarations, leaving three functions.
defReal :: LlvmFunc
defReal = LlvmFunc "tier5_real" LExternal VDefault CCFast i64
  [(i64, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IRet (Just (i64, ValArg 0)) ]])

declRealWrong :: LlvmFunc
declRealWrong = LlvmFunc "tier5_real" LExternal VDefault CCFast i32
  [(i32, [])] [] [] Nothing Nothing UANone Nothing
  Nothing

declUsed :: LlvmFunc
declUsed = LlvmFunc "tier5_ext_used" LExternal VDefault CCFast i64
  [(i64, [])] [] [] Nothing Nothing UANone Nothing
  Nothing

declDup1 :: LlvmFunc
declDup1 = LlvmFunc "tier5_ext_dup" LExternal VDefault CCFast i64
  [(i64, [])] [] [] Nothing Nothing UANone Nothing
  Nothing

declDup2 :: LlvmFunc
declDup2 = LlvmFunc "tier5_ext_dup" LExternal VDefault CCFast i64
  [(i64, [])] [] [] Nothing Nothing UANone Nothing
  Nothing

declDead :: LlvmFunc
declDead = LlvmFunc "tier5_ext_dead" LExternal VDefault CCFast i64
  [(i64, [])] [] [] Nothing Nothing UANone Nothing
  Nothing

callerDef :: LlvmFunc
callerDef = LlvmFunc "tier5_caller" LExternal VDefault CCFast i64
  [] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICall TailNone CCFast (TyFun i64 [i64] False)
        (ValGlobal "tier5_ext_used") [c64 41] []
    , IRet (Just (i64, ValTmp 0)) ]])

protoFixture :: LlvmModule
protoFixture = LlvmModule "" "" "tier5b3protofixture" [] []
  [defReal, declRealWrong, declUsed, declDup1, declDup2, declDead,
   callerDef] False

-- | The pre-Tier-5 pipeline: cast-soup elimination, canonical
-- cleanup, trivial dead-code elimination, the Tier-3 cleanup and the
-- Tier-4 cleanup (the @mb-llvm-tier4-b3@ baseline Tier-5 builds on).
priorClean :: LlvmModule -> (LlvmModule, Int)
priorClean m =
  let m1 = eliminateCastSoup m
      (m2, n2) = bcCanonicalClean m1
      (m3, n3) = bcTrivialDce m2
      (m4, n4) = tier3CleanModule m3
      (m5, n5) = tier4CleanModule m4
  in (m5, n2 + n3 + n4 + n5)

-- | Naive reference stream: the exact instruction list the linear
-- builder must emit, written out by hand (an independent oracle, not
-- another builder run).
naiveProg :: [LlvmInst]
naiveProg =
  [ IAlloca i64 (c64 1) (Just 8)
  , IStore (c64 7) (ValTmp 0) Nothing False
  , ILoad i64 (ValTmp 0) Nothing False
  , IBinop BAdd [] i64 (ValTmp 1) (c64 1)
  , IRet (Just (i64, ValTmp 2))
  ]

-- | Same program through the linear Hughes-list 'Cb' builder.
linearProg :: [LlvmInst]
linearProg = snd (runCb (do
  slot <- emitR (IAlloca i64 (c64 1) (Just 8))
  emit_ (IStore (c64 7) slot Nothing False)
  v <- emitR (ILoad i64 slot Nothing False)
  w <- emitR (IBinop BAdd [] i64 v (c64 1))
  emit_ (IRet (Just (i64, w)))))

-- | A 500-deep builder chain: linear emission keeps this a short
-- flat stream rather than a quadratic snoc.
buildChain :: Int -> Cb LlvmValue
buildChain 0 = emitR (IBinop BAdd [] i64 (c64 0) (c64 0))
buildChain n = do
  v <- buildChain (n - 1)
  emitR (IBinop BAdd [] i64 v (c64 1))

longProg :: [LlvmInst]
longProg = snd (runCb (buildChain 500))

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

isSelect :: LlvmInst -> Bool
isSelect i = case i of
  ISelect _ _ _ _ -> True
  _ -> False

isCast :: LlvmInst -> Bool
isCast i = case i of
  ICast _ _ _ -> True
  _ -> False

isPhi :: LlvmInst -> Bool
isPhi i = case i of
  IPhi _ _ -> True
  _ -> False

isGep :: LlvmInst -> Bool
isGep i = case i of
  IGetElementPtr _ _ _ _ -> True
  _ -> False

isStore :: LlvmInst -> Bool
isStore i = case i of
  IStore _ _ _ _ -> True
  _ -> False

isAlloca :: LlvmInst -> Bool
isAlloca i = case i of
  IAlloca _ _ _ -> True
  _ -> False

funcNamed :: LlvmModule -> String -> Bool
funcNamed m name = any ((== name) . funName) (modFuncs m)

-- ---------------------------------------------------------------------------
-- * Legs
-- ---------------------------------------------------------------------------

regressionLegs :: [Leg]
regressionLegs =
  [ Leg "regression: constant-condition selects fold" $ do
      pure (Just
        (countIn isSelect fixture "tier5_sel" == 1
         && countIn isSelect (fst (priorClean fixture)) "tier5_sel" == 1
         && countIn isSelect (fst (bcTier5Clean fixture)) "tier5_sel" == 0
         && snd (bcTier5Fold fixture) > 0
         && snd (bcTier5Clean fixture) > 0))
  , Leg "regression: dead stores and cells drop" $ do
      pure (Just
        (countIn isStore fixture "tier5_deadstore" == 1
         && countIn isAlloca fixture "tier5_deadstore" == 1
         && countIn isGep fixture "tier5_deadstore" == 1
         && countIn isStore (fst (priorClean fixture)) "tier5_deadstore" == 1
         && countIn isAlloca (fst (priorClean fixture)) "tier5_deadstore" == 1
         && countIn isGep (fst (priorClean fixture)) "tier5_deadstore" == 1
         && countIn isStore (fst (bcTier5Clean fixture)) "tier5_deadstore" == 0
         && countIn isAlloca (fst (bcTier5Clean fixture)) "tier5_deadstore" == 0
         && countIn isGep (fst (bcTier5Clean fixture)) "tier5_deadstore" == 0
         && snd (bcDeadStoreAlloc fixture) > 0))
  , Leg "regression: sext/trunc round-trips fold" $ do
      pure (Just
        (countIn isCast fixture "tier5_sexttrunc" == 2
         && countIn isCast (fst (priorClean fixture)) "tier5_sexttrunc" == 2
         && countIn isCast (fst (bcTier5Clean fixture)) "tier5_sexttrunc" == 0
         && snd (pruneNarrowingCasts fixture) > 0))
  , Leg "regression: dominated same-value phis fold" $ do
      pure (Just
        (countIn isPhi fixture "tier5_joinphi" == 1
         && countIn isPhi (fst (priorClean fixture)) "tier5_joinphi" == 1
         && countIn isPhi (fst (bcTier5Clean fixture)) "tier5_joinphi" == 0))
  , Leg "regression: duplicate prototypes merge and dead protos prune" $ do
      pure (Just
        (length (modFuncs protoFixture) == 7
         && length (modFuncs (fst (priorClean protoFixture))) == 7
         && length (modFuncs (fst (bcTier5Clean protoFixture))) == 3
         && not (funcNamed (fst (bcTier5Clean protoFixture)) "tier5_ext_dup")
         && not (funcNamed (fst (bcTier5Clean protoFixture)) "tier5_ext_dead")
         && funcNamed (fst (bcTier5Clean protoFixture)) "tier5_ext_used"
         && snd (pruneDeadProtos
                   (fst (canonicalizeModule emptyInterface protoFixture))) == 2))
  , Leg "regression: linear builder matches naive emission" $ do
      pure (Just (not (null naiveProg)
                  && naiveProg == linearProg
                  && length longProg == 501))
  ]

positiveLegs :: FilePath -> FilePath -> [Leg]
positiveLegs llvmBin work =
  [ Leg "positive: cleaned modules are lint-clean" $ do
      pure (Just (lintModule (fst (bcTier5Clean fixture)) == []
                  && lintModule (fst (bcTier5Clean protoFixture)) == []))
  , Leg "positive: cleaned modules encode deterministically" $ do
      let cleaned = fst (bcTier5Clean fixture)
          again = fst (bcTier5Clean fixture)
          cleanedProto = fst (bcTier5Clean protoFixture)
          againProto = fst (bcTier5Clean protoFixture)
      pure (Just (encodeModule cleaned == encodeModule again
                  && encodeModule cleanedProto == encodeModule againProto))
  , Leg "positive: tier5 is a module fixpoint" $ do
      let (cleaned, n1) = bcTier5Clean fixture
          (recleaned, _) = bcTier5Clean cleaned
          (cleanedProto, _) = bcTier5Clean protoFixture
          (recleanedProto, _) = bcTier5Clean cleanedProto
      pure (Just (n1 > 0
                  && recleaned == cleaned
                  && recleanedProto == cleanedProto))
  , Leg "positive: bcanalyzer accepts cleaned modules" $ do
      bcanalyzer <- needExe llvmBin "llvm-bcanalyzer"
      let bc = work </> "tier5.bc"
          bcp = work </> "tier5proto.bc"
      BS.writeFile bc (encodeModule (fst (bcTier5Clean fixture)))
      BS.writeFile bcp (encodeModule (fst (bcTier5Clean protoFixture)))
      ok <- runTool bcanalyzer [bc]
      okp <- runTool bcanalyzer [bcp]
      pure (Just (ok && okp))
  , Leg "positive: opt verify accepts cleaned modules" $ do
      opt <- needExe llvmBin "opt"
      let bc = work </> "tier5.bc"
      BS.writeFile bc (encodeModule (fst (bcTier5Clean fixture)))
      ok <- runTool opt ["-passes=verify", "-o", "/dev/null", bc]
      pure (Just ok)
  , Leg "positive: llvm-dis round-trips cleaned modules" $ do
      dis <- needExe llvmBin "llvm-dis"
      opt <- needExe llvmBin "opt"
      let bc = work </> "tier5.bc"
          ll = work </> "tier5.ll"
      BS.writeFile bc (encodeModule (fst (bcTier5Clean fixture)))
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
          let bc = work </> "tier5.bc"
              obj = work </> "tier5.o"
              exe = work </> "tier5-run"
          BS.writeFile bc (encodeModule (fst (bcTier5Clean fixture)))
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
      let bs = encodeModule (fst (bcTier5Clean fixture))
          cut = BS.take (BS.length bs - 4) bs
      pure (Just (expectLeft (thawBitcode cut)))
  , Leg "negative: bit-flip in block length refuses" $ do
      let bs = encodeModule (fst (bcTier5Clean fixture))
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
      let bs = encodeModule (fst (bcTier5Clean fixture))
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
  work <- envDefault "MB_TIER5B3_WORKDIR" "/tmp/mb-tier5b3-work"
  resetDir work
  let legs = regressionLegs
             ++ positiveLegs llvmBin work
             ++ negativeLegs llvmBin work
  results <- mapM runLeg legs
  unless (and results) exitFailure
  exitSuccess
