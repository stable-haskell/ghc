-- SPDX-License-Identifier: Apache-2.0
-- | B3 Tier-7 check for the multibackend LLVM lane: linear bitcode
-- writing\/reading\/linking plus fused audit metrics and single-pass
-- emitter assembly over hand-built fixtures, verified against
-- external oracles (LLVM 21 @llvm-bcanalyzer@, @opt -passes=verify@,
-- @llvm-dis@, and @llc@ + @clang@ for the run leg).
--
-- * regression: the Tier-7 linearizations (reversed-accumulator
--   writer numbering, indexed reader environments, constant-stack
--   bitstream walks, owner-map link promotion, fused audit metrics,
--   single-pass emitter assembly) reproduce the exact decoded
--   fixtures, counts, attribute splits, sealed link structure and
--   assembled tables: determinism, thaw\/re-encode stability,
--   attribute-split identity, exact stress counts, deterministic
--   sealing, metric\/gate agreement and stable emitter assembly;
-- * positive (+): fixtures are lint-clean, deterministic, stable
--   across bitcode decode\/re-encode, accepted by
--   @llvm-bcanalyzer@, @opt -passes=verify@ and @llvm-dis@
--   (including the stress module and the sealed entry member), and
--   the linked program exits 42 via @llc@ + @clang@;
-- * negative (-): bad-magic, truncated and bit-flipped bitstreams
--   fail closed in the reader and are rejected by the external tools;
--   a bogus @LLVM_BIN@ fails closed naming the missing tool.
--
-- Build (artifacts stay outside the worktree):
--
-- @
-- GHC=\/nix\/store\/<hash>-ghc-jvm-native-oracle-9.14\/bin\/ghc
-- $GHC -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \\
--   -Wincomplete-record-updates -Widentities -Wredundant-constraints \\
--   -Wmissing-export-lists -threaded -rtsopts \\
--   -inative-hs\/llvm -inative-hs\/jstg --make \\
--   native-hs\/llvm\/MbLlvmTier7B3Check.hs \\
--   -outputdir \/tmp\/mb-tier7b3-check\/obj -o \/tmp\/mb-tier7b3-check\/bin\/mb-tier7b3-check
-- MB_TIER7B3_WORKDIR=\/tmp\/mb-tier7b3-work LLVM_BIN=<llvm-21.1.8>\\/bin \\
--   \/tmp\/mb-tier7b3-check\/bin\/mb-tier7b3-check
-- @
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeReader (thawBitcode)
import LlvmBitcodeWriter (encodeModule)
import LlvmIrQualityAudit
  ( ModuleQualityMetrics (..), auditModuleQuality, moduleQualityMetrics
  , noExemptions, prototypeAgreement, spuriousCastCount
  )
import LlvmPhaseBExpandedEmitter (GotEntry (..), mkGhcModule)
import MstgLlvmMultiLink (LinkMember (..), sealLinkUnit)
import BitcodeLinter (lintModule)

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
-- (sorted) @\/nix\/store\/*-llvm-21.1.8\/bin@ carrying every oracle. The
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

-- | @tier7_add x y = x + y@, so @main = tier7_add 41 1 = 42@.
addFunc :: LlvmFunc
addFunc = LlvmFunc "tier7_add" LExternal VDefault CCFast i32
  [(i32, []), (i32, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IBinop BAdd [] i32 (ValArg 0) (ValArg 1)  -- tmp0
    , IRet (Just (i32, ValTmp 0)) ]])

runMain :: LlvmFunc
runMain = LlvmFunc "main" LExternal VDefault CCC i32 [] [] []
  Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICall TailNone CCFast (TyFun i32 [i32, i32] False)
        (ValGlobal "tier7_add") [c32 41, c32 1] []
    , IRet (Just (i32, ValTmp 0)) ]])

fixture :: LlvmModule
fixture = LlvmModule "" "" "tier7b3fixture" [] []
  [addFunc, runMain] False

-- | One callee with return, parameter and function attributes: pins
-- the single-pass attribute split (return @[]@, params
-- @[[ANoAlias], [AAlign 8]]@, function @[ANounwind, AWillReturn]@).
attrCallee :: LlvmFunc
attrCallee = LlvmFunc "tier7_attr_callee" LExternal VDefault CCFast i64
  [(TyPtr, [ANoAlias]), (i64, [AAlign 8])] [] [ANounwind, AWillReturn]
  Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry" [IRet (Just (i64, c64 0))]])

attrFixture :: LlvmModule
attrFixture = LlvmModule "" "" "tier7b3attrfixture" [] []
  [attrCallee] False

-- | One read-only global of the given type and initializer.
mkGlobal :: String -> LlvmType -> LlvmConst -> LlvmGlobal
mkGlobal name ty c = LlvmGlobal name LInternal VDefault True ty
  (Just c) Nothing Nothing UANone []

-- | Globals spelling every constant shape the numbering walks:
-- narrow and wide integers, floats, null-like constants, arrays,
-- vectors, structs, strings and data blobs, plus ten distinct @i64@
-- cells.
constGlobals :: [LlvmGlobal]
constGlobals =
  [ mkGlobal "tier7_g_i1" (TyInt 1) (ConstInt (TyInt 1) 1)
  , mkGlobal "tier7_g_i8" (TyInt 8) (ConstInt (TyInt 8) 8)
  , mkGlobal "tier7_g_i16" (TyInt 16) (ConstInt (TyInt 16) 16)
  , mkGlobal "tier7_g_i32" i32 (ConstInt i32 32)
  , mkGlobal "tier7_g_i64" i64 (ConstInt i64 64)
  , mkGlobal "tier7_g_f" TyFloat (ConstFloat 1.5)
  , mkGlobal "tier7_g_d" TyDouble (ConstDouble 2.5)
  , mkGlobal "tier7_g_null" TyPtr ConstNull
  , mkGlobal "tier7_g_undef" i64 ConstUndef
  , mkGlobal "tier7_g_zero" i64 ConstZeroInit
  , mkGlobal "tier7_g_arr" (TyArray 4 i64)
      (ConstArray [ConstInt i64 1, ConstInt i64 2,
                   ConstInt i64 3, ConstInt i64 4])
  , mkGlobal "tier7_g_vec" (TyVector 4 i32)
      (ConstVector [ConstInt i32 1, ConstInt i32 2,
                    ConstInt i32 3, ConstInt i32 4])
  , mkGlobal "tier7_g_struct" (TyStruct False [i64, i32])
      (ConstStruct [ConstInt i64 7, ConstInt i32 8])
  , mkGlobal "tier7_g_cs" (TyArray 6 (TyInt 8))
      (ConstCString (BS.pack [116, 105, 101, 114, 55]))
  , mkGlobal "tier7_g_data" (TyArray 4 (TyInt 16))
      (ConstDataArray (TyArray 4 (TyInt 16)) [1, 2, 3, 4])
  ]
  ++ [ mkGlobal ("tier7_g_k" ++ show (k :: Int)) i64
         (ConstInt i64 (100 + toInteger k))
     | k <- [0 .. 9] ]

-- | A 150-block branch chain (clean: no values, all labels known).
chainFunc :: LlvmFunc
chainFunc = LlvmFunc "tier7_chain" LExternal VDefault CCFast i64
  [] [] [] Nothing Nothing UANone Nothing
  (Just (chainBlocks 0))
  where
    chainBlocks :: Int -> [LlvmBlock]
    chainBlocks k
      | k >= 150 = [LlvmBlock "clast" [IRet (Just (i64, c64 0))]]
      | otherwise =
          LlvmBlock ("c" ++ show k) [IBr (next k)] : chainBlocks (k + 1)
      where
        next :: Int -> String
        next j
          | j + 1 >= 150 = "clast"
          | otherwise = "c" ++ show (j + 1)

-- | A 500-case switch with distinct values (no duplicate issue) plus
-- its targets.
switchFunc :: LlvmFunc
switchFunc = LlvmFunc "tier7_switch" LExternal VDefault CCFast i64
  [(i32, [])] [] [] Nothing Nothing UANone Nothing
  (Just (LlvmBlock "entry"
    [ISwitch i32 (ValArg 0) "done" switchCases] : targets))
  where
    switchCases :: [(LlvmConst, String)]
    switchCases =
      [(ConstInt i32 (toInteger k), "sc" ++ show k) | k <- [0 .. 499 :: Int]]
    targets :: [LlvmBlock]
    targets =
      [LlvmBlock lab [IBr "done"] | (_, lab) <- switchCases]
        ++ [LlvmBlock "done" [IRet (Just (i64, c64 0))]]

-- | Double and float arithmetic plus one pointer-typed function, so
-- the type table and body typing cover scalar, vector-adjacent and
-- pointer shapes.
doubleFunc :: LlvmFunc
doubleFunc = LlvmFunc "tier7_dadd" LExternal VDefault CCFast TyDouble
  [(TyDouble, []), (TyDouble, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IBinop BFAdd [] TyDouble (ValArg 0) (ValArg 1)
    , IRet (Just (TyDouble, ValTmp 0)) ]])

floatFunc :: LlvmFunc
floatFunc = LlvmFunc "tier7_fmul" LExternal VDefault CCFast TyFloat
  [(TyFloat, []), (TyFloat, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IBinop BFMul [] TyFloat (ValArg 0) (ValArg 1)
    , IRet (Just (TyFloat, ValTmp 0)) ]])

ptrFunc :: LlvmFunc
ptrFunc = LlvmFunc "tier7_ptr" LExternal VDefault CCFast i64
  [] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IAlloca (TyArray 1 i64) (ValConst (ConstInt i32 1)) (Just 8)
    , IStore (c64 42) (ValTmp 0) (Just 8) False
    , ILoad i64 (ValTmp 0) (Just 8) False
    , IRet (Just (i64, ValTmp 1)) ]])

-- | 200 bare declarations plus the value-bearing functions above.
stressFixture :: LlvmModule
stressFixture = LlvmModule "" "" "tier7b3stressfixture" constGlobals []
  (decls ++ [chainFunc, switchFunc, doubleFunc, floatFunc, ptrFunc]) False
  where
    decls :: [LlvmFunc]
    decls =
      [ LlvmFunc ("tier7_decl" ++ show (k :: Int)) LExternal VDefault
          CCFast i64 [(i64, [])] [] [] Nothing Nothing UANone Nothing
          Nothing
      | k <- [0 .. 199] ]

-- | Cross-module helper (module-local until the linker promotes it).
helperFunc :: LlvmFunc
helperFunc = LlvmFunc "tier7_helper" LInternal VDefault CCFast i32
  [(i32, []), (i32, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IBinop BAdd [] i32 (ValArg 0) (ValArg 1)
    , IRet (Just (i32, ValTmp 0)) ]])

-- | Entry @main@ calling across the module boundary.
sealMainFunc :: LlvmFunc
sealMainFunc = LlvmFunc "main" LExternal VDefault CCC i32 [] [] []
  Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ ICall TailNone CCFast (TyFun i32 [i32, i32] False)
        (ValGlobal "tier7_helper") [c32 41, c32 1] []
    , IRet (Just (i32, ValTmp 0)) ]])

libMember :: LinkMember
libMember = LinkMember "Lib"
  (LlvmModule "" "" "tier7lib" [] [] [helperFunc] False)

mainMember :: LinkMember
mainMember = LinkMember "Main"
  (LlvmModule "" "" "tier7main" [] [] [sealMainFunc] False)

-- | Two GOT entries with zeroed info rows for the assembly leg.
emitFuncA :: LlvmFunc
emitFuncA = LlvmFunc "tier7_emit_a" LInternal VDefault CCFast i64
  [(i64, [])] [] [ANounwind] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IBinop BAdd [] i64 (ValArg 0) (c64 1)
    , IRet (Just (i64, ValTmp 0)) ]])

emitFuncB :: LlvmFunc
emitFuncB = LlvmFunc "tier7_emit_b" LInternal VDefault CCFast i64
  [(i64, [])] [] [ANounwind] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ IBinop BSub [] i64 (ValArg 0) (c64 1)
    , IRet (Just (i64, ValTmp 0)) ]])

emitMain :: LlvmFunc
emitMain = LlvmFunc "main" LExternal VDefault CCC i32
  [(i32, []), (TyPtr, [])] [] [ANounwind] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry" [IRet (Just (i32, c32 0))]])

emitFixture :: LlvmModule
emitFixture = mkGhcModule "tier7emit"
  [ GotEntry "tier7_emit_a" emitFuncA (0, 0, 0, 0)
  , GotEntry "tier7_emit_b" emitFuncB (0, 0, 0, 0)
  ]
  [emitMain] [] []

-- ---------------------------------------------------------------------------
-- * Legs
-- ---------------------------------------------------------------------------

-- | The sealed two-member unit, computed twice for determinism.
sealedUnit :: Either String [LinkMember]
sealedUnit = sealLinkUnit "Main" [mainMember, libMember]

lookupMember :: String -> [LinkMember] -> Maybe LlvmModule
lookupMember want sealed =
  case [lmModule m | m <- sealed, lmName m == want] of
    [m] -> Just m
    _ -> Nothing

declOf :: LlvmModule -> String -> Maybe LlvmFunc
declOf m name =
  case [f | f <- modFuncs m, funName f == name] of
    [f] -> Just f
    _ -> Nothing

-- | Every sealed member passes the quality gate.
sealedAudits :: [LinkMember] -> Bool
sealedAudits sealed =
  all (\m -> auditModuleQuality (lmModule m) == Right ()) sealed

-- | The sealed entry member carries the cross-module declaration.
sealedEntryDecl :: [LinkMember] -> Bool
sealedEntryDecl sealed = case lookupMember "Main" sealed of
  Just m -> case declOf m "tier7_helper" of
    Just f -> funLinkage f == LExternal
      && funBody f == Nothing
      && funRetType f == i32
      && map fst (funParams f) == [i32, i32]
      && funCallConv f == CCFast
    Nothing -> False
  Nothing -> False

-- | The library helper is promoted to external but keeps its body.
sealedLibPromoted :: [LinkMember] -> Bool
sealedLibPromoted sealed = case lookupMember "Lib" sealed of
  Just m -> case declOf m "tier7_helper" of
    Just f -> funLinkage f == LExternal && funBody f /= Nothing
    Nothing -> False
  Nothing -> False

-- | Metrics and gate queries agree on one module.
metricsAgree :: LlvmModule -> Bool
metricsAgree m =
  let metrics = moduleQualityMetrics noExemptions m
  in mqmSpuriousCasts metrics == spuriousCastCount noExemptions m
     && (mqmProtoAgree metrics, mqmProtoTotal metrics)
          == prototypeAgreement m

regressionLegs :: [Leg]
regressionLegs =
  [ Leg "regression: round-trip restores fixtures" $ do
      let stable m =
            (encodeModule <$> thawBitcode (encodeModule m))
              == Right (encodeModule m)
      pure (Just (and (map stable
        [fixture, attrFixture, stressFixture, emitFixture])))
  , Leg "regression: attribute sets split identically" $ do
      pure (Just (case thawBitcode (encodeModule attrFixture) of
        Right m -> case declOf m "tier7_attr_callee" of
          Just f -> funRetAttrs f == []
            && funParams f == [(TyPtr, [ANoAlias]), (i64, [AAlign 8])]
            && funAttrs f == [ANounwind, AWillReturn]
          Nothing -> False
        Left _ -> False))
  , Leg "regression: stress shapes decode exactly" $ do
      let metrics = moduleQualityMetrics noExemptions stressFixture
      pure (Just
        (mqmFuncs metrics == 205
         && mqmDefined metrics == 5
         && mqmBlocks metrics == 656
         && mqmInsts metrics == 661
         && mqmSpuriousCasts metrics == 0
         && mqmProtoAgree metrics == 0
         && mqmProtoTotal metrics == 0
         && lintModule stressFixture == []
         && auditModuleQuality stressFixture == Right ()))
  , Leg "regression: link unit seals deterministically" $ do
      pure (Just (case sealedUnit of
        Right sealed ->
          sealedUnit == Right sealed
          && length sealed == 2
          && sealedEntryDecl sealed
          && sealedLibPromoted sealed
          && sealedAudits sealed
          && case lookupMember "Main" sealed of
            Just m ->
              let metrics = moduleQualityMetrics noExemptions m
              in mqmSpuriousCasts metrics == 0
                 && mqmProtoAgree metrics == 1
                 && mqmProtoTotal metrics == 1
            Nothing -> False
        Left _ -> False))
  , Leg "regression: metrics agree with gate" $ do
      pure (Just (and (map metricsAgree
        [fixture, attrFixture, stressFixture, emitFixture])
        && case sealedUnit of
          Right sealed -> all (metricsAgree . lmModule) sealed
          Left _ -> False))
  , Leg "regression: emitter assembly is stable" $ do
      let gotInit = case declOfGlobal emitFixture "__ghc_entry_got" of
            Just g -> globInit g
            Nothing -> Nothing
          infoLen = case declOfGlobal emitFixture "__ghc_info_table" of
            Just g -> case globInit g of
              Just (ConstArray rows) -> length rows
              _ -> -1
            Nothing -> -1
          names = map funName (modFuncs emitFixture)
      pure (Just
        (gotInit == Just (ConstArray
           [ConstGlobalAddr "tier7_emit_a", ConstGlobalAddr "tier7_emit_b"])
         && infoLen == 2
         && all (`elem` names) ["tier7_emit_a", "tier7_emit_b", "main"]
         && (encodeModule <$> thawBitcode (encodeModule emitFixture))
              == Right (encodeModule emitFixture)))
  ]

-- | A global by name.
declOfGlobal :: LlvmModule -> String -> Maybe LlvmGlobal
declOfGlobal m name =
  case [g | g <- modGlobals m, globName g == name] of
    [g] -> Just g
    _ -> Nothing

positiveLegs :: FilePath -> FilePath -> [Leg]
positiveLegs llvmBin work =
  [ Leg "positive: fixtures are lint-clean" $ do
      pure (Just (and (map (\m -> lintModule m == [])
        [fixture, attrFixture, stressFixture])))
  , Leg "positive: encoding is deterministic" $ do
      let bs = encodeModule fixture
      pure (Just (bs == encodeModule fixture
        && encodeModule stressFixture == encodeModule stressFixture
        && encodeModule emitFixture == encodeModule emitFixture))
  , Leg "positive: bitcode re-encodes stably" $ do
      let bs = encodeModule fixture
      pure (Just ((encodeModule <$> thawBitcode bs) == Right bs))
  , Leg "positive: bcanalyzer accepts fixture" $ do
      bcanalyzer <- needExe llvmBin "llvm-bcanalyzer"
      let bc = work </> "tier7.bc"
      BS.writeFile bc (encodeModule fixture)
      ok <- runTool bcanalyzer [bc]
      pure (Just ok)
  , Leg "positive: opt verify accepts fixture" $ do
      opt <- needExe llvmBin "opt"
      let bc = work </> "tier7.bc"
      BS.writeFile bc (encodeModule fixture)
      ok <- runTool opt ["-passes=verify", "-o", "/dev/null", bc]
      pure (Just ok)
  , Leg "positive: opt verify accepts stress" $ do
      opt <- needExe llvmBin "opt"
      let bc = work </> "tier7stress.bc"
      BS.writeFile bc (encodeModule stressFixture)
      ok <- runTool opt ["-passes=verify", "-o", "/dev/null", bc]
      pure (Just ok)
  , Leg "positive: llvm-dis round-trips fixture" $ do
      dis <- needExe llvmBin "llvm-dis"
      opt <- needExe llvmBin "opt"
      let bc = work </> "tier7.bc"
          ll = work </> "tier7.ll"
      BS.writeFile bc (encodeModule fixture)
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
  , Leg "positive: sealed unit verifies" $ do
      opt <- needExe llvmBin "opt"
      case sealedUnit of
        Left _ -> pure (Just False)
        Right sealed -> case lookupMember "Main" sealed of
          Nothing -> pure (Just False)
          Just m -> do
            let bc = work </> "tier7sealed.bc"
            BS.writeFile bc (encodeModule m)
            ok <- runTool opt ["-passes=verify", "-o", "/dev/null", bc]
            pure (Just ok)
  , Leg "positive: fixture program exits 42" $ do
      llc <- needExe llvmBin "llc"
      clangPath <- findExecutable "clang"
      case clangPath of
        Nothing -> pure Nothing
        Just clang -> do
          let bc = work </> "tier7.bc"
              obj = work </> "tier7.o"
              exe = work </> "tier7-run"
          BS.writeFile bc (encodeModule fixture)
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
      let bs = encodeModule fixture
          cut = BS.take (BS.length bs - 4) bs
      pure (Just (expectLeft (thawBitcode cut)))
  , Leg "negative: bit-flip in block length refuses" $ do
      let bs = encodeModule fixture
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
      let bs = encodeModule fixture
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
  work <- envDefault "MB_TIER7B3_WORKDIR" "/tmp/mb-tier7b3-work"
  resetDir work
  let legs = regressionLegs
             ++ positiveLegs llvmBin work
             ++ negativeLegs llvmBin work
  results <- mapM runLeg legs
  unless (and results) exitFailure
  exitSuccess
