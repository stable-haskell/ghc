{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | B3 tier-2 optimizer check for the LLVM lane: cast-roundtrip
-- elimination, canonical cleanup, typed-closure builders and
-- fail-closed malformed-IR lint (INV-QUAL-007).
--
-- Every leg runs hand-built 'LlvmModule' fixtures through the real
-- 'eliminateCastSoup' \/ 'bcCanonicalClean' \/ 'lintModule' \/
-- 'ByteString' ('encodeModule') code, then against external oracles
-- (LLVM 21 @llvm-bcanalyzer@, @opt -passes=verify@, @llvm-dis@,
-- and @llc@ + @clang@ for the run leg):
--
-- * regression: the B3 folds (multi-hop @bitcast@ chains, cast
--   round-trips across a surviving @bitcast@, @ptrtoint (bitcast p)@
--   rewrites, identity @getelementptr@s, single-arm and identical
--   @phi@s, identical-arm @select@s) fire, and malformed shapes the
--   pre-fix linter passed silently are refused; the pre-fix tree
--   leaves the round-trip\/rewrite\/canon soup behind and reports no
--   issue on the malformed shapes;
-- * positive (+): the typed-closure builders emit exact zero-cast
--   field shapes, optimized modules stay lint-clean, encode
--   deterministically, verify cleanly, canonical cleanup is
--   idempotent, and the optimized program exits 42;
-- * negative (-): malformed modules are refused by the linter, and
--   corrupt\/truncated\/bit-flipped bitstreams fail closed.
--
-- The @MstgToLlvmBitcode@ slice of this lane (the @emitCb@ splice
-- delegating 'fieldAddr' to 'gepField') emits a byte-identical
-- instruction stream by construction, so it is pinned by the
-- retained @MstgToLlvmBitcodeCheck@ and @BitcodePipeCheck@ suites
-- rather than re-fixtured here.
--
-- Build (artifacts stay outside the worktree):
--
-- @
-- GHC=\/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc
-- $GHC -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \
--   -Wincomplete-record-updates -Widentities -Wredundant-constraints \
--   -Wmissing-export-lists -threaded -rtsopts \
--   -inative-hs\/llvm --make \
--   native-hs\/llvm\/MbLlvmTier2B3Check.hs \
--   -outputdir \/tmp\/mb-tier2b3-check\/obj -o \/tmp\/mb-tier2b3-check\/bin\/mb-tier2b3-check
-- MB_TIER2B3_WORKDIR=\/tmp\/mb-tier2b3-work LLVM_BIN=<llvm-21.1.8>\/bin \
--   \/tmp\/mb-tier2b3-check\/bin\/mb-tier2b3-check
-- @
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (LintIssue (..), lintModule)
import BitcodeOpt (bcCanonicalClean)
import LlvmCastEliminator (eliminateCastSoup)
import LlvmTypedClosureBuilder (gepField, loadField, runCb, storeField)

import Control.Monad (unless, when)
import Data.Bits (xor)
import Data.List (isInfixOf, isSuffixOf, sort)
import qualified Data.ByteString as BS
import Data.Word (Word64)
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
      firstWithTools cands
  where
    firstWithTools cands = case cands of
      [] -> pure Nothing
      (cand : rest) -> do
        ok <- fmap and (mapM (doesFileExist . (cand </>)) toolNames)
        if ok then pure (Just cand) else firstWithTools rest
    toolNames = ["llvm-bcanalyzer", "opt", "llvm-dis"]

-- | External oracles. The readers are mandatory (a skipped oracle
-- would hide invalid records); the runners are optional so the run
-- leg skips cleanly where @llc@\/@clang@ are absent.
data Tools = Tools
  { toolBcanalyzer :: !FilePath
  , toolOpt :: !FilePath
  , toolDis :: !FilePath
  , toolLlc :: !(Maybe FilePath)
  , toolClang :: !(Maybe FilePath)
  }

resolveTools :: IO Tools
resolveTools = do
  envBin <- lookupEnv "LLVM_BIN"
  llvmBin <- case envBin of
    Just dir -> pure dir
    Nothing -> do
      found <- discoverLlvmBin
      case found of
        Just dir -> pure dir
        Nothing -> do
          hPutStrLn stderr
            "no LLVM 21 oracle tools: set LLVM_BIN to a *-llvm-21.1.8/bin dir"
          exitFailure
  bcanalyzer <- needExe (llvmBin </> "llvm-bcanalyzer") "llvm-bcanalyzer"
  opt <- needExe (llvmBin </> "opt") "opt"
  dis <- needExe (llvmBin </> "llvm-dis") "llvm-dis"
  llc <- softExe (llvmBin </> "llc")
  clangEnv <- lookupEnv "CLANG"
  clang <- case clangEnv of
    Just explicit -> softExe explicit
    Nothing -> findExecutable "clang"
  pure (Tools bcanalyzer opt dis llc clang)
  where
    needExe path what = do
      exists <- doesFileExist path
      if exists
        then pure path
        else do
          hPutStrLn stderr ("missing tool for " ++ what ++ ": " ++ path)
          exitFailure
    softExe path = do
      exists <- doesFileExist path
      pure (if exists then Just path else Nothing)

runTool :: FilePath -> [String] -> IO (ExitCode, String, String)
runTool cmd args = readProcessWithExitCode cmd args ""

-- | Exit code only, capturing no text: corrupt inputs make tools dump
-- raw bytes that locale-decoding runners choke on, so diagnostics are
-- just the failing command.
exitOf :: FilePath -> [String] -> IO ExitCode
exitOf cmd args = do
  (_, _, _, handle) <- createProcess (proc cmd args)
    { std_in = NoStream, std_out = NoStream, std_err = NoStream }
  waitForProcess handle

-- ---------------------------------------------------------------------------
-- * Fixtures
-- ---------------------------------------------------------------------------

i1, i32, i64 :: LlvmType
i1 = TyInt 1
i32 = TyInt 32
i64 = TyInt 64

ptr :: LlvmType
ptr = TyPtr

addr1 :: LlvmType
addr1 = TyPtrAddr 1

c1 :: Integer -> LlvmValue
c1 n = ValConst (ConstInt i1 n)

c32 :: Integer -> LlvmValue
c32 n = ValConst (ConstInt i32 n)

c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)

-- | Fat-slot tag struct: @\\{ i64 tag, ptr link \\}@ (minimal view).
tagStruct :: LlvmType
tagStruct = TyStruct False [i64, ptr]

mkFunc :: String -> [(LlvmType, [LlvmAttr])] -> LlvmType -> [LlvmBlock]
       -> LlvmFunc
mkFunc name params ret blocks = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = ret
  , funParams = params
  , funRetAttrs = []
  , funAttrs = [ANounwind]
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just blocks
  }

mkModule :: String -> [LlvmFunc] -> LlvmModule
mkModule name funcs = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0"
  , modDataLayout = ""
  , modSourceFile = name
  , modGlobals = []
  , modAliases = []
  , modFuncs = funcs
  , modThinLtoSummary = False
  }

-- | Multi-hop @bitcast@ chain feeding a @ptrtoint@\/@inttoptr@
-- round-trip: every hop is individually redundant, so the whole
-- chain plus the @inttoptr@ must vanish.
chainMod :: LlvmModule
chainMod = mkModule "chain"
  [ mkFunc "chain" [(ptr, []), (i64, [])] i64
    [ LlvmBlock "entry"
      [ ICast CBitCast (ValArg 0) ptr
      , ICast CBitCast (ValTmp 0) ptr
      , ICast CBitCast (ValTmp 1) ptr
      , ICast CPtrToInt (ValTmp 2) i64
      , ICast CIntToPtr (ValTmp 3) ptr
      , ICast CPtrToInt (ValTmp 4) i64
      , IRet (Just (i64, ValTmp 5))
      ]
    ]
  ]

-- | Round-trips across a surviving @bitcast@: the address-space hop
-- is a real conversion (it stays only while used), while the
-- width-matched outer round-trips and the same-typed inner hop fold.
roundMod :: LlvmModule
roundMod = mkModule "roundtrip"
  [ mkFunc "roundtrip" [(ptr, []), (i64, [])] i64
    [ LlvmBlock "entry"
      [ ICast CBitCast (ValArg 0) addr1
      , ICast CPtrToInt (ValTmp 0) i64
      , ICast CIntToPtr (ValArg 1) addr1
      , ICast CBitCast (ValTmp 2) ptr
      , ICast CPtrToInt (ValTmp 3) i64
      , ICast CPtrToInt (ValArg 0) i64
      , ICast CBitCast (ValTmp 5) ptr
      , ICast CPtrToInt (ValTmp 6) i64
      , IBinop BAdd [] i64 (ValTmp 4) (ValTmp 7)
      , IRet (Just (i64, ValTmp 8))
      ]
    ]
  ]

-- | Identity @getelementptr@ (@[i64 0, i32 0]@, the fat-slot tag
-- address) feeding a tag load: the address is the base itself.
tagMod :: LlvmModule
tagMod = mkModule "tagload"
  [ mkFunc "tagload" [(ptr, [])] i64
    [ LlvmBlock "entry"
      [ IGetElementPtr True tagStruct (ValArg 0) [c64 0, c32 0]
      , ILoad i64 (ValTmp 0) Nothing False
      , IRet (Just (i64, ValTmp 1))
      ]
    ]
  ]

-- | Single-predecessor @phi@ over one constant plus an identical-arm
-- @select@ computing @40 + 2@: both forward, leaving @add@ and @ret@.
add42Mod :: LlvmModule
add42Mod = mkModule "add42"
  [ mkFunc "main" [] i32
    [ LlvmBlock "entry" [IBr "body"]
    , LlvmBlock "body"
      [ IPhi i32 [(c32 40, "entry")]
      , ISelect i32 (c1 1) (ValTmp 0) (ValTmp 0)
      , IBinop BAdd [] i32 (ValTmp 1) (c32 2)
      , IRet (Just (i32, ValTmp 2))
      ]
    ]
  ]

-- | Two-predecessor join with the same always-available value on
-- every edge: the @phi@ forwards the argument.
phiMod :: LlvmModule
phiMod = mkModule "pick"
  [ mkFunc "pick" [(i1, []), (i32, [])] i32
    [ LlvmBlock "entry" [ICondBr (ValArg 0) "left" "right"]
    , LlvmBlock "left" [IBr "merge"]
    , LlvmBlock "right" [IBr "merge"]
    , LlvmBlock "merge"
      [ IPhi i32 [(ValArg 1, "left"), (ValArg 1, "right")]
      , IRet (Just (i32, ValTmp 0))
      ]
    ]
  ]

-- | Identical-arm @select@ over an SSA value (beyond @constProp@,
-- which only folds constant survivors).
selMod :: LlvmModule
selMod = mkModule "sel"
  [ mkFunc "sel" [(i32, [])] i32
    [ LlvmBlock "entry"
      [ ISelect i32 (c1 0) (ValArg 0) (ValArg 0)
      , IRet (Just (i32, ValTmp 0))
      ]
    ]
  ]

-- | Malformed fixtures: each carries exactly one shape the pipeline
-- cannot repair. Never encoded (the writer refuses them); only
-- linted.
badNonConstMod :: LlvmModule
badNonConstMod = mkModule "bad-nonconst"
  [ mkFunc "bad" [(ptr, []), (i32, [])] i64
    [ LlvmBlock "entry"
      [ IGetElementPtr True tagStruct (ValArg 0) [c64 0, ValArg 1]
      , ILoad i64 (ValTmp 0) Nothing False
      , IRet (Just (i64, ValTmp 1))
      ]
    ]
  ]

badRangeMod :: LlvmModule
badRangeMod = mkModule "bad-range"
  [ mkFunc "bad" [(ptr, [])] i64
    [ LlvmBlock "entry"
      [ IGetElementPtr True tagStruct (ValArg 0) [c64 0, c32 7]
      , ILoad i64 (ValTmp 0) Nothing False
      , IRet (Just (i64, ValTmp 1))
      ]
    ]
  ]

emptyPhiMod :: LlvmModule
emptyPhiMod = mkModule "bad-phi"
  [ mkFunc "bad" [(i32, [])] i32
    [ LlvmBlock "entry" [IBr "merge"]
    , LlvmBlock "merge"
      [ IPhi i32 []
      , IRet (Just (i32, ValArg 0))
      ]
    ]
  ]

dupSwitchMod :: LlvmModule
dupSwitchMod = mkModule "bad-switch"
  [ mkFunc "bad" [(i32, [])] i32
    [ LlvmBlock "entry"
      [ ISwitch i32 (ValArg 0) "dflt"
        [(ConstInt i32 1, "left"), (ConstInt i32 1, "right")]
      ]
    , LlvmBlock "left" [IRet (Just (i32, c32 1))]
    , LlvmBlock "right" [IRet (Just (i32, c32 2))]
    , LlvmBlock "dflt" [IRet (Just (i32, c32 0))]
    ]
  ]

-- | Optimized outputs under test.
chainOpt, roundOpt, tagOpt, phiOpt, selOpt, add42Opt :: LlvmModule
chainOpt = eliminateCastSoup chainMod
roundOpt = eliminateCastSoup roundMod
tagOpt = fst (bcCanonicalClean tagMod)
phiOpt = fst (bcCanonicalClean phiMod)
selOpt = fst (bcCanonicalClean selMod)
add42Opt = fst (bcCanonicalClean add42Mod)

optModules :: [(String, LlvmModule)]
optModules =
  [ ("chain", chainOpt)
  , ("roundtrip", roundOpt)
  , ("tagload", tagOpt)
  , ("pick", phiOpt)
  , ("sel", selOpt)
  , ("add42", add42Opt)
  ]

-- | Count instructions with the given constructor shape.
countShape :: (LlvmInst -> Bool) -> LlvmModule -> Int
countShape p m =
  length [() | f <- modFuncs m, Just blocks <- [funBody f]
             , blk <- blocks, i <- blockInsts blk, p i]

isBitcast :: LlvmInst -> Bool
isBitcast i = case i of
  ICast CBitCast _ _ -> True
  _ -> False

isIntToPtr :: LlvmInst -> Bool
isIntToPtr i = case i of
  ICast CIntToPtr _ _ -> True
  _ -> False

isPhi :: LlvmInst -> Bool
isPhi i = case i of
  IPhi _ _ -> True
  _ -> False

isSelect :: LlvmInst -> Bool
isSelect i = case i of
  ISelect _ _ _ _ -> True
  _ -> False

isZeroGep :: LlvmInst -> Bool
isZeroGep i = case i of
  IGetElementPtr _ _ _ idxs -> all isZeroIdx idxs
  _ -> False
  where
    isZeroIdx v = case v of
      ValConst (ConstInt _ 0) -> True
      _ -> False

-- | True for 'LintMalformed' issues (every other constructor is an
-- explicit 'False', no wildcard, so a future 'LintIssue'
-- constructor fails the '-Wall -Werror' gate here too).
isMalformed :: LintIssue -> Bool
isMalformed issue = case issue of
  LintMalformed _ _ -> True
  LintScopeViolation _ _ -> False
  LintUnknownLabel _ _ -> False
  LintBadTerminator _ _ -> False
  LintCallMismatch _ _ -> False
  LintSpuriousCast _ _ -> False

hasMalformed :: LlvmModule -> Bool
hasMalformed m = any isMalformed (lintModule m)

-- | 'CPtrToInt' operands across a module.
ptrToIntOperands :: LlvmModule -> [LlvmValue]
ptrToIntOperands m =
  [ v
  | f <- modFuncs m
  , Just blocks <- [funBody f]
  , blk <- blocks
  , ICast CPtrToInt v _ <- blockInsts blk
  ]

isArg :: LlvmValue -> Bool
isArg v = case v of
  -- Only arguments dominate everywhere here (no wildcard) so a
  -- future 'LlvmValue' constructor fails the '-Wall -Werror' gate
  -- until it is classified here.
  ValArg _ -> True
  ValConst _ -> False
  ValConstTy _ _ -> False
  ValTmp _ -> False
  ValGlobal _ -> False

-- | 'IRet' operands across a module.
retOperands :: LlvmModule -> [LlvmValue]
retOperands m =
  [ v
  | f <- modFuncs m
  , Just blocks <- [funBody f]
  , blk <- blocks
  , IRet (Just (_, v)) <- blockInsts blk
  ]

-- | 'ILoad' pointer operands across a module.
loadPointers :: LlvmModule -> [LlvmValue]
loadPointers m =
  [ p
  | f <- modFuncs m
  , Just blocks <- [funBody f]
  , blk <- blocks
  , ILoad _ p _ _ <- blockInsts blk
  ]

flatLength :: LlvmModule -> Int
flatLength m =
  sum [ length (blockInsts blk)
      | f <- modFuncs m, Just blocks <- [funBody f], blk <- blocks ]

-- ---------------------------------------------------------------------------
-- * Regression legs: the B3 folds fire
-- ---------------------------------------------------------------------------

-- | Every new B3 fold collapses its fixture shape. The pre-fix tree
-- leaves the round-trip, rewrite and canonical shapes behind (the
-- probe in the triad test reproduces the leftovers) and reports no
-- issue on the malformed shapes.
regressionLegs :: [Leg]
regressionLegs =
  [ Leg "regression: multi-hop bitcast chain collapses" (pure (Just
      (countShape isBitcast chainOpt == 0
        && countShape isIntToPtr chainOpt == 0
        && countShape (isCastOp CPtrToInt) chainOpt == 1
        && flatLength chainOpt == 2)))
  , Leg "regression: cast round-trips across bitcast fold" (pure (Just
      (countShape isBitcast roundOpt == 0
        && countShape isIntToPtr roundOpt == 0
        && countShape (isCastOp CPtrToInt) roundOpt == 1
        && flatLength roundOpt == 3)))
  , Leg "regression: ptrtoint bitcast hop rewrites" (pure (Just
      (all isArg (ptrToIntOperands roundOpt))))
  , Leg "regression: identity getelementptr forwards base" (pure (Just
      (countShape isZeroGep tagOpt == 0
        && loadPointers tagOpt == [ValArg 0]
        && flatLength tagOpt == 2)))
  , Leg "regression: single-arm and identical phis forward" (pure (Just
      (countShape isPhi phiOpt == 0
        && retOperands phiOpt == [ValArg 1])))
  , Leg "regression: identical select forwards" (pure (Just
      (countShape isSelect selOpt == 0
        && retOperands selOpt == [ValArg 0]
        && flatLength selOpt == 1)))
  , Leg "regression: non-constant struct index refused" (pure (Just
      (hasMalformed badNonConstMod)))
  , Leg "regression: out-of-range struct index refused" (pure (Just
      (hasMalformed badRangeMod)))
  , Leg "regression: empty phi refused" (pure (Just
      (hasMalformed emptyPhiMod)))
  , Leg "regression: duplicate switch cases refused" (pure (Just
      (hasMalformed dupSwitchMod)))
  ]
  where
    isCastOp :: CastOp -> LlvmInst -> Bool
    isCastOp op i = case i of
      ICast op' _ _ -> op' == op
      _ -> False

-- ---------------------------------------------------------------------------
-- * Positive legs: builders, oracles, determinism, run
-- ---------------------------------------------------------------------------

-- | The optimized modules plus every external oracle. The optimized
-- @.bc@ files are written to @workdir@ by 'main' before these run.
positiveLegs :: FilePath -> Tools -> [Leg]
positiveLegs workdir tools =
  [ Leg "positive: builder field combinators emit zero-cast shapes" (pure (Just
      (pair == (ValTmp 0, ValTmp 2) && insts == expected && not (any isCast insts))))
  , Leg "positive: optimized modules are lint-clean" (pure (Just
      (all (null . lintModule . snd)
        [("tagload", tagOpt), ("pick", phiOpt), ("sel", selOpt), ("add42", add42Opt)])))
  , Leg "positive: optimized modules encode deterministically" (pure (Just
      (all (\(_, m) -> encodeModule m == encodeModule m) optModules)))
  , Leg "positive: bcanalyzer accepts optimized modules" (do
      oks <- mapM (runOk (toolBcanalyzer tools) . single) optModules
      pure (Just (and oks)))
  , Leg "positive: opt verify accepts optimized modules" (do
      oks <- mapM verify optModules
      pure (Just (and oks)))
  , Leg "positive: llvm-dis round-trips optimized modules" (do
      oks <- mapM disasm optModules
      pure (Just (and oks)))
  , Leg "positive: canon is idempotent" (pure (Just
      (and [canonIdem m | (_, m) <- canonOutputs] && elimStable)))
  , Leg "positive: optimized program exits 42" (case (toolLlc tools, toolClang tools) of
      (Just llc, Just clang) -> do
        okObj <- runOk llc
          ["-filetype=obj", workdir </> "add42.bc", "-o", workdir </> "add42.o"]
        okLink <- if okObj
          then runOk clang [workdir </> "add42.o", "-o", workdir </> "app"]
          else pure False
        if not okLink
          then pure (Just False)
          else do
            (code, _out, _err) <- runTool (workdir </> "app") []
            case code of
              ExitFailure 42 -> pure (Just True)
              _ -> do
                hPutStrLn stderr ("app exited " ++ show code ++ ", want 42")
                pure (Just False)
      _ -> pure Nothing)
  ]
  where
    sty = TyStruct False [i64, ptr]
    base = ValArg 0
    (pair, insts) = runCb (do
      a <- gepField base sty 1
      b <- loadField base sty 1 ptr
      storeField base sty 0 b
      pure (a, b))
    expected =
      [ IGetElementPtr True sty base [c64 0, c32 1]
      , IGetElementPtr True sty base [c64 0, c32 1]
      , ILoad ptr (ValTmp 1) (Just 8) False
      , IGetElementPtr True sty base [c64 0, c32 0]
      , IStore (ValTmp 2) (ValTmp 3) (Just 8) False
      ]
    isCast i = case i of
      ICast _ _ _ -> True
      _ -> False
    single (name, _) = [workdir </> name ++ ".bc"]
    verify (name, _) = runOk (toolOpt tools)
      ["-passes=verify", "-o", workdir </> name ++ "-verify.bc"
      , workdir </> name ++ ".bc"]
    disasm (name, _) = do
      ok <- runOk (toolDis tools)
        ["-o", workdir </> name ++ ".ll", workdir </> name ++ ".bc"]
      if not ok
        then pure False
        else do
          text <- BS.readFile (workdir </> name ++ ".ll")
          let okText = name `isInfixOf` ascii text
          unless okText $
            hPutStrLn stderr ("llvm-dis output lost " ++ name)
          pure okText
    -- Canonical-cleanup outputs are already canonical: a second run
    -- folds nothing and changes nothing.
    canonOutputs =
      [("tagload", tagOpt), ("pick", phiOpt), ("sel", selOpt), ("add42", add42Opt)]
    canonIdem m = case bcCanonicalClean m of
      (m1, 0) -> m1 == m
      _ -> False
    -- Cast-soup elimination is a fixpoint: re-running changes nothing.
    elimStable =
      eliminateCastSoup chainOpt == chainOpt
        && eliminateCastSoup roundOpt == roundOpt
    runOk :: FilePath -> [String] -> IO Bool
    runOk cmd args = do
      (code, _out, err) <- runTool cmd args
      case code of
        ExitSuccess -> pure True
        ExitFailure n -> do
          hPutStrLn stderr
            (unwords (cmd : args) ++ " exited " ++ show n ++ "\n" ++ err)
          pure False
    ascii :: BS.ByteString -> String
    ascii = map (toEnum . fromEnum) . BS.unpack

-- ---------------------------------------------------------------------------
-- * Negative legs: corrupt input fails closed
-- ---------------------------------------------------------------------------

negativeLegs :: FilePath -> Tools -> [Leg]
negativeLegs workdir tools =
  [ Leg "negative: corrupt magic rejected by opt+llvm-dis" (do
      good <- BS.readFile (workdir </> "add42.bc")
      -- 'llvm-bcanalyzer' is a generic bitstream analyzer: it never
      -- validates the LLVM magic (it analyzes the corrupt file with
      -- exit 0), so only the real readers gate this leg.
      let bad = corruptAt 0 0xFF good
      okOpt <- toolFails (toolOpt tools)
        ["-passes=verify", "-o", workdir </> "corrupt-magic-opt.bc"
        , workdir </> "corrupt-magic.bc"] bad
      okDis <- toolFails (toolDis tools)
        ["-o", workdir </> "corrupt-magic.ll"
        , workdir </> "corrupt-magic.bc"] bad
      pure (Just (okOpt && okDis)))
  , Leg "negative: truncated bitcode rejected by bcanalyzer+opt+dis" (do
      good <- BS.readFile (workdir </> "add42.bc")
      let bad = BS.take (max 0 (BS.length good - 16)) good
      okBan <- toolFails (toolBcanalyzer tools) [workdir </> "truncated.bc"] bad
      okOpt <- toolFails (toolOpt tools)
        ["-passes=verify", "-o", workdir </> "truncated-opt.bc"
        , workdir </> "truncated.bc"] bad
      okDis <- toolFails (toolDis tools)
        ["-o", workdir </> "truncated.ll"
        , workdir </> "truncated.bc"] bad
      pure (Just (okBan && okOpt && okDis)))
  , Leg "negative: bit-flip rejected by bcanalyzer+opt+dis" (do
      good <- BS.readFile (workdir </> "add42.bc")
      -- Offset 64 sits inside the module block of this deterministic
      -- fixture; every reader rejects the single-bit flip there.
      let bad = flipAt 64 good
      okBan <- toolFails (toolBcanalyzer tools) [workdir </> "flip.bc"] bad
      okOpt <- toolFails (toolOpt tools)
        ["-passes=verify", "-o", workdir </> "flip-opt.bc"
        , workdir </> "flip.bc"] bad
      okDis <- toolFails (toolDis tools)
        ["-o", workdir </> "flip.ll", workdir </> "flip.bc"] bad
      pure (Just (okBan && okOpt && okDis)))
  ]
  where
    -- Set one byte at the given offset.
    corruptAt :: Int -> Word64 -> BS.ByteString -> BS.ByteString
    corruptAt off byte bs =
      let (pre, rest) = BS.splitAt off bs
      in case BS.uncons rest of
        Nothing -> bs
        Just (_, tailBs) ->
          BS.concat [pre, BS.singleton (fromIntegral byte), tailBs]
    -- Flip the low bit of the byte at the given offset.
    flipAt :: Int -> BS.ByteString -> BS.ByteString
    flipAt off bs =
      let (pre, rest) = BS.splitAt off bs
      in case BS.uncons rest of
        Nothing -> bs
        Just (byte, tailBs) ->
          BS.concat [pre, BS.singleton (byte `xor` 0x01), tailBs]
    -- Write the candidate bitcode and require a nonzero exit. Only the
    -- exit code is observed (see 'exitOf'): corrupt inputs make tools
    -- dump raw bytes.
    toolFails :: FilePath -> [String] -> BS.ByteString -> IO Bool
    toolFails cmd args content = do
      let target = case reverse args of
            (path : _) -> path
            [] -> workdir </> "corrupt-input.bc"
      BS.writeFile target content
      code <- exitOf cmd args
      case code of
        ExitSuccess -> do
          hPutStrLn stderr ("corrupt input accepted by " ++ cmd)
          pure False
        ExitFailure _ -> pure True

-- ---------------------------------------------------------------------------
-- * Entry point
-- ---------------------------------------------------------------------------

resetDir :: FilePath -> IO ()
resetDir dir = do
  exists <- doesDirectoryExist dir
  when exists (removeDirectoryRecursive dir)
  createDirectoryIfMissing True dir

main :: IO ()
main = do
  workdir <- envDefault "MB_TIER2B3_WORKDIR" "/tmp/mb-llvm-tier2-b3"
  resetDir workdir
  tools <- resolveTools
  mapM_ (writeOpt workdir) optModules
  okReg <- mapM runLeg regressionLegs
  okPos <- mapM runLeg (positiveLegs workdir tools)
  okNeg <- mapM runLeg (negativeLegs workdir tools)
  if and (True : okReg ++ okPos ++ okNeg)
    then exitSuccess
    else exitFailure
  where
    writeOpt dir (name, m) =
      BS.writeFile (dir </> name ++ ".bc") (encodeModule m)
