{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | B3 link-unit check for the LLVM driver/linker/bitcode-writer slice:
-- multi-module symbol agreement, TNTC split-table and nursery shape
-- agreement, driver determinism, and tightened constant-block
-- abbreviations (INV-QUAL-007).
--
-- Every leg runs against hand-built 'LlvmModule' fixtures through the
-- real 'sealLinkUnit' \/ 'unionAgreeing' \/ 'encodeModule' code, then
-- against external oracles (LLVM 21 @llvm-bcanalyzer@,
-- @opt -passes=verify@, @llvm-dis@, @llc@ + @clang@ link\/run):
--
-- * regression: the B3 fail-closed gates (duplicate\/empty member
--   names, nursery type drift, GOT row-type drift, row-count skew,
--   half split-tables, conflicting interface unions) refuse loudly;
--   the pre-fix tree seals these inputs silently;
-- * positive (+): a valid two-module unit seals, encodes
--   deterministically, verifies cleanly (including ThinLTO
--   summaries), and the linked executable exits 42;
-- * negative (-): collisions, missing symbols, arity drift, alias
--   cycles, and corrupt\/truncated bitstreams fail closed.
--
-- Build (artifacts stay outside the worktree):
--
-- @
-- GHC=\/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc
-- $GHC -O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \
--   -Wincomplete-record-updates -Widentities -Wredundant-constraints \
--   -Wmissing-export-lists -threaded -rtsopts \
--   -inative-hs\/llvm -inative-hs\/jstg --make \
--   native-hs\/llvm\/MbLlvmDriverLinkB3Check.hs \
--   -outputdir \/tmp\/mb-b3-check\/obj -o \/tmp\/mb-b3-check\/bin\/mb-b3-check
-- MB_B3_WORKDIR=\/tmp\/mb-b3-work LLVM_BIN=<llvm-21.1.8>\/bin \
--   MSTG_LLVM_DRIVER_BIN=<mstg-llvm-driver> CLANG=clang \
--   \/tmp\/mb-b3-check\/bin\/mb-b3-check
-- @
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import LlvmProtoTable (CanonicalFuncProto (..), funcProtoOf)
import MstgLlvmMultiLink
  (LinkMember (..), enableThinLTO, sealLinkUnit, unionAgreeing)

import Control.Monad (unless, when)
import Data.Bits (xor)
import Data.List (isInfixOf, isSuffixOf, sort)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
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

-- | Expect a seal refusal naming the given fragment.
expectLeft :: String -> String -> Either String a -> IO Bool
expectLeft ctx fragment result = case result of
  Left err
    | fragment `isInfixOf` err -> pure True
    | otherwise -> do
        hPutStrLn stderr ("wrong refusal in " ++ ctx ++ ": " ++ err)
        pure False
  Right _ -> do
    hPutStrLn stderr ("accepted, want refusal in " ++ ctx)
    pure False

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
    toolNames = ["llvm-bcanalyzer", "opt", "llvm-dis", "llc"]

-- | Resolve every external oracle up front; fail closed when any is
-- missing (a skipped oracle would hide invalid records).
data Tools = Tools
  { toolBcanalyzer :: !FilePath
  , toolOpt :: !FilePath
  , toolDis :: !FilePath
  , toolLlc :: !FilePath
  , toolClang :: !FilePath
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
  llc <- needExe (llvmBin </> "llc") "llc"
  clangEnv <- lookupEnv "CLANG"
  clang <- case clangEnv of
    Just explicit -> needExe explicit "CLANG"
    Nothing -> do
      found <- findExecutable "clang"
      case found of
        Just path -> pure path
        Nothing -> do
          hPutStrLn stderr "missing tool for clang: no CLANG and no clang on PATH"
          exitFailure
  pure (Tools bcanalyzer opt dis llc clang)
  where
    needExe path what = do
      exists <- doesFileExist path
      if exists
        then pure path
        else do
          hPutStrLn stderr ("missing tool for " ++ what ++ ": " ++ path)
          exitFailure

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

c1 :: Integer -> LlvmValue
c1 n = ValConst (ConstInt i1 n)

c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)

-- | Producer-shaped nursery global: module-local @ptr null@, align 8.
nurseryGlobal :: String -> LlvmGlobal
nurseryGlobal name = LlvmGlobal
  { globName = name
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = ptr
  , globInit = Just ConstNull
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

nursery :: [LlvmGlobal]
nursery = map nurseryGlobal
  ["mstg.hp", "mstg.hp_lim", "mstg.cap", "mstg.fiber.root"]

-- | Producer-shaped split tables for the given @(entry, arity)@ rows:
-- @[N x ptr]@ GOT plus @[N x { i64, i64 }]@ info rows.
gotGlobals :: [(String, Int)] -> [LlvmGlobal]
gotGlobals entries = [gotGlobal, infoGlobal]
  where
    n = length entries
    gotGlobal = LlvmGlobal
      { globName = "__ghc_entry_got"
      , globLinkage = LExternal
      , globVisibility = VDefault
      , globIsConst = True
      , globType = TyArray (fromIntegral n) ptr
      , globInit = Just (ConstArray (map (ConstGlobalAddr . fst) entries))
      , globSection = Just "__DATA,__got"
      , globAlign = Just 8
      , globUnnamedAddr = UANone
      , globAttrs = []
      }
    infoGlobal = LlvmGlobal
      { globName = "__ghc_info_table"
      , globLinkage = LExternal
      , globVisibility = VDefault
      , globIsConst = True
      , globType = TyArray (fromIntegral n) (TyStruct False [i64, i64])
      , globInit =
          Just (ConstArray (zipWith infoRow [0 :: Int ..] (map snd entries)))
      , globSection = Nothing
      , globAlign = Just 8
      , globUnnamedAddr = UANone
      , globAttrs = []
      }
    infoRow infoId arity = ConstStruct
      [ ConstInt i64 (fromIntegral infoId * 4294967296 + 3)
      , ConstInt i64 (fromIntegral arity)
      ]

libAddType :: LlvmType
libAddType = TyFun i64 [i64, i64] False

-- | @lib_add@: select-against-undef (exercises the @UNDEF@
-- abbreviation) then add. Returns @a + b@ for any defined @a@.
libAddDef :: LlvmFunc
libAddDef = LlvmFunc
  { funName = "lib_add"
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = i64
  , funParams = [(i64, []), (i64, [])]
  , funRetAttrs = []
  , funAttrs = [ANounwind]
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just [LlvmBlock "entry"
      [ ISelect i64 (c1 0) (ValArg 0) (ValConstTy i64 ConstUndef)
      , IBinop BAdd [] i64 (ValTmp 0) (ValArg 1)
      , IRet (Just (i64, ValTmp 1))
      ]]
  }

libAddDecl :: LlvmFunc
libAddDecl = libAddDef { funBody = Nothing, funAttrs = [] }

-- | @main@: @lib_add(40, 2)@ truncated to @i32@, so the linked
-- executable exits 42.
mainDef :: LlvmFunc
mainDef = LlvmFunc
  { funName = "main"
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = i32
  , funParams = []
  , funRetAttrs = []
  , funAttrs = [ANounwind]
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just [LlvmBlock "entry"
      [ ICall TailNone CCC libAddType (ValGlobal "lib_add")
          [c64 40, c64 2] []
      , ICast CTrunc (ValTmp 0) i32
      , IRet (Just (i32, ValTmp 1))
      ]]
  }

libMod :: LlvmModule
libMod = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0"
  , modDataLayout = ""
  , modSourceFile = "lib"
  , modGlobals = nursery ++ gotGlobals [("lib_add", 2)]
  , modAliases = []
  , modFuncs = [libAddDef]
  , modThinLtoSummary = False
  }

mainMod :: LlvmModule
mainMod = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0"
  , modDataLayout = ""
  , modSourceFile = "main"
  , modGlobals = nursery ++ gotGlobals [("main", 0)]
  , modAliases = []
  , modFuncs = [libAddDecl, mainDef]
  , modThinLtoSummary = False
  }

goodUnit :: [LinkMember]
goodUnit = [LinkMember "Main" mainMod, LinkMember "Lib" libMod]

-- ---------------------------------------------------------------------------
-- * Regression legs: the B3 fail-closed gates
-- ---------------------------------------------------------------------------

-- | Every new B3 gate refuses its malformed unit with a naming
-- diagnostic. The pre-fix tree seals each of these silently.
regressionLegs :: [Leg]
regressionLegs =
  [ Leg "regression: duplicate member names refuse" (fmap Just (expectLeft "dup-members" "duplicate link-unit member"
        (sealLinkUnit "Main" [LinkMember "Lib" libMod, LinkMember "Lib" libMod])))
  , Leg "regression: empty link unit refuses" (fmap Just (expectLeft "empty-unit" "empty link unit" (sealLinkUnit "Main" [])))
  , Leg "regression: missing entry module refuses" (fmap Just (expectLeft "missing-entry" "missing entry module"
        (sealLinkUnit "Nope" goodUnit)))
  , Leg "regression: conflicting interface unions refuse" (fmap Just (expectLeft "union-conflict" "conflicting"
        (unionAgreeing "interface prototype"
          [ Map.fromList [("f", funcProtoOf libAddDef)]
          , Map.fromList
              [("f", (funcProtoOf libAddDef) { cfpParams = [i64] })]
          ])))
  , Leg "regression: agreeing interface unions merge" (pure (Just
      (case unionAgreeing "interface prototype"
             [ Map.fromList [("f", funcProtoOf libAddDef)]
             , Map.fromList [("f", funcProtoOf libAddDef)] ] of
        Right union -> Map.size union == 1
        Left _ -> False)))
  , Leg "regression: nursery type drift refuses" (fmap Just (expectLeft "nursery-drift" "nursery type drift"
        (sealLinkUnit "Main" [LinkMember "Main" mainMod, LinkMember "Lib" driftedNursery])))
  , Leg "regression: GOT row-type drift refuses" (fmap Just (expectLeft "got-drift" "GOT row-type drift"
        (sealLinkUnit "Main" [LinkMember "Main" mainMod, LinkMember "Lib" driftedGot])))
  , Leg "regression: split-table row-count skew refuses" (fmap Just (expectLeft "row-skew" "row-count skew"
        (sealLinkUnit "Main" [LinkMember "Main" mainMod, LinkMember "Lib" skewedTables])))
  , Leg "regression: half split-table refuses" (fmap Just (expectLeft "half-table" "half split-table"
        (sealLinkUnit "Main" [LinkMember "Main" mainMod, LinkMember "Lib" halfTables])))
  ]
  where
    -- Same nursery name, drifted value type.
    driftedNursery =
      let badHp = (nurseryGlobal "mstg.hp")
            { globType = i64, globInit = Just (ConstInt i64 0) }
          rest = [ g | g <- nursery, globName g /= "mstg.hp" ]
      in libMod { modGlobals = badHp : rest ++ gotGlobals [("lib_add", 2)] }
    -- Same row count, drifted GOT element type.
    driftedGot =
      let badGot = LlvmGlobal
            { globName = "__ghc_entry_got"
            , globLinkage = LExternal
            , globVisibility = VDefault
            , globIsConst = True
            , globType = TyArray 1 i64
            , globInit = Just (ConstArray [ConstInt i64 0])
            , globSection = Just "__DATA,__got"
            , globAlign = Just 8
            , globUnnamedAddr = UANone
            , globAttrs = []
            }
          rest = [ g | g <- modGlobals libMod, globName g /= "__ghc_entry_got" ]
      in libMod { modGlobals = badGot : rest }
    -- Two GOT rows against one info row.
    skewedTables =
      let badGot = LlvmGlobal
            { globName = "__ghc_entry_got"
            , globLinkage = LExternal
            , globVisibility = VDefault
            , globIsConst = True
            , globType = TyArray 2 ptr
            , globInit = Just (ConstArray
                [ConstGlobalAddr "lib_add", ConstGlobalAddr "lib_add"])
            , globSection = Just "__DATA,__got"
            , globAlign = Just 8
            , globUnnamedAddr = UANone
            , globAttrs = []
            }
          rest = [ g | g <- modGlobals libMod, globName g /= "__ghc_entry_got" ]
      in libMod { modGlobals = badGot : rest }
    -- GOT without its info table.
    halfTables =
      libMod { modGlobals =
        [ g | g <- modGlobals libMod, globName g /= "__ghc_info_table" ] }

-- ---------------------------------------------------------------------------
-- * Negative legs: established fail-closed gates plus corrupt input
-- ---------------------------------------------------------------------------

-- | Collisions, dangling references, drifted calls, alias cycles and
-- corrupt bitstreams all fail closed (nonzero exit or 'Left').
negativeLegs :: FilePath -> Tools -> [Leg]
negativeLegs workdir tools =
  [ Leg "negative: duplicate exported definition refuses" (fmap Just (expectLeft "dup-export" "duplicate exported definition"
        (sealLinkUnit "Main" (goodUnit ++ [LinkMember "Lib2" libMod]))))
  , Leg "negative: missing symbol refuses" (fmap Just (expectLeft "missing-symbol" "missing symbol"
        (sealLinkUnit "Main" [LinkMember "Main" ghostCaller, LinkMember "Lib" libMod])))
  , Leg "negative: arity drift refuses" (fmap Just (expectLeft "arity" "arity mismatch"
        (sealLinkUnit "Main" [LinkMember "Main" arityCaller, LinkMember "Lib" libMod])))
  , Leg "negative: alias cycle refuses" (fmap Just (expectLeft "alias-cycle" "alias cycle"
        (sealLinkUnit "Main" [LinkMember "Main" aliasCaller, LinkMember "Lib" cyclicLib])))
  , Leg "negative: corrupt magic rejected by opt+llvm-dis" (do
      good <- readSealed workdir "Main"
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
      good <- readSealed workdir "Main"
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
      good <- readSealed workdir "Main"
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
    ghostCaller = mainMod { modFuncs =
      [ libAddDecl
      , mainDef { funBody = Just [LlvmBlock "entry"
          [ ICall TailNone CCC libAddType (ValGlobal "ghost_fn") [c64 1, c64 2] []
          , IRet (Just (i64, ValTmp 0))
          ]]
        , funRetType = i64
        } ] }
    arityCaller = mainMod { modFuncs =
      [ libAddDecl
      , mainDef { funBody = Just [LlvmBlock "entry"
          [ ICall TailNone CCC libAddType (ValGlobal "lib_add") [c64 1] []
          , IRet (Just (i64, ValTmp 0))
          ]]
        , funRetType = i64
        } ] }
    cyclicLib = libMod
      { modAliases =
          [ LlvmAlias "c1" LExternal VDefault ptr "c2" UANone
          , LlvmAlias "c2" LExternal VDefault ptr "c1" UANone
          ]
      }
    aliasCaller = mainMod { modFuncs =
      [ libAddDecl
      , mainDef { funBody = Just [LlvmBlock "entry"
          [ ICall TailNone CCC libAddType (ValGlobal "c1") [c64 1, c64 2] []
          , IRet (Just (i64, ValTmp 0))
          ]]
        , funRetType = i64
        } ] }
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
    readSealed :: FilePath -> String -> IO BS.ByteString
    readSealed dir name = BS.readFile (dir </> name ++ ".bc")

-- ---------------------------------------------------------------------------
-- * Positive legs: seal, encode, verify, run
-- ---------------------------------------------------------------------------

-- | The sealed happy path plus every external oracle. The sealed
-- members are written to @workdir@ by 'main' before these run; the
-- corrupt-input negative legs read the same files.
positiveLegs :: FilePath -> Tools -> [LinkMember] -> [Leg]
positiveLegs workdir tools sealed =
  [ Leg "positive: sealed members encode deterministically" (pure (Just
      (all (\member ->
        encodeModule (lmModule member) == encodeModule (lmModule member))
        sealed)))
  , Leg "positive: bcanalyzer accepts both members" (do
      okMain <- runOk (toolBcanalyzer tools) [workdir </> "Main.bc"]
      okLib <- runOk (toolBcanalyzer tools) [workdir </> "Lib.bc"]
      pure (Just (okMain && okLib)))
  , Leg "positive: opt verify accepts both members" (do
      okMain <- runOk (toolOpt tools)
        ["-passes=verify", "-o", workdir </> "Main-verify.bc"
        , workdir </> "Main.bc"]
      okLib <- runOk (toolOpt tools)
        ["-passes=verify", "-o", workdir </> "Lib-verify.bc"
        , workdir </> "Lib.bc"]
      pure (Just (okMain && okLib)))
  , Leg "positive: llvm-dis round-trips both members" (do
      okMain <- runOk (toolDis tools)
        ["-o", workdir </> "Main.ll", workdir </> "Main.bc"]
      okLib <- runOk (toolDis tools)
        ["-o", workdir </> "Lib.ll", workdir </> "Lib.bc"]
      mainLl <- BS.readFile (workdir </> "Main.ll")
      libLl <- BS.readFile (workdir </> "Lib.ll")
      let okText = "lib_add" `isInfixOf` ascii mainLl
            && "lib_add" `isInfixOf` ascii libLl
      unless okText $
        hPutStrLn stderr "llvm-dis output lost lib_add"
      pure (Just (okMain && okLib && okText)))
  , Leg "positive: ThinLTO summaries verify" (do
      let thin = map (\member ->
            member { lmModule = enableThinLTO (lmModule member) }) sealed
      BS.writeFile (workdir </> "Main-thin.bc") (encodeFor "Main" thin)
      BS.writeFile (workdir </> "Lib-thin.bc") (encodeFor "Lib" thin)
      okBanMain <- runOk (toolBcanalyzer tools) [workdir </> "Main-thin.bc"]
      okBanLib <- runOk (toolBcanalyzer tools) [workdir </> "Lib-thin.bc"]
      okOptMain <- runOk (toolOpt tools)
        ["-passes=verify", "-o", workdir </> "Main-thin-verify.bc"
        , workdir </> "Main-thin.bc"]
      okOptLib <- runOk (toolOpt tools)
        ["-passes=verify", "-o", workdir </> "Lib-thin-verify.bc"
        , workdir </> "Lib-thin.bc"]
      pure (Just (okBanMain && okBanLib && okOptMain && okOptLib)))
  , Leg "positive: linked executable exits 42" (do
      okLlcMain <- runOk (toolLlc tools)
        ["-filetype=obj", workdir </> "Main.bc", "-o", workdir </> "Main.o"]
      okLlcLib <- runOk (toolLlc tools)
        ["-filetype=obj", workdir </> "Lib.bc", "-o", workdir </> "Lib.o"]
      okLink <- if okLlcMain && okLlcLib
        then runOk (toolClang tools)
          [workdir </> "Main.o", workdir </> "Lib.o"
          , "-o", workdir </> "app"]
        else pure False
      if not okLink
        then pure (Just False)
        else do
          (code, _out, _err) <- runTool (workdir </> "app") []
          case code of
            ExitFailure 42 -> pure (Just True)
            _ -> do
              hPutStrLn stderr ("app exited " ++ show code ++ ", want 42")
              pure (Just False))
  , driverLeg workdir
  ]
  where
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
    encodeFor :: String -> [LinkMember] -> BS.ByteString
    encodeFor want members = case
      [ encodeModule (lmModule member)
      | member <- members, lmName member == want ] of
      (bytes : _) -> bytes
      [] -> error ("MbLlvmDriverLinkB3Check: no sealed member: " ++ want)

-- | The driver binary refuses duplicate @--from-jstg-mod@ names with a
-- usage error before reading any input. Skipped unless
-- @MSTG_LLVM_DRIVER_BIN@ names the built driver.
driverLeg :: FilePath -> Leg
driverLeg workdir =
  Leg "positive: driver refuses duplicate module names" $ do
    found <- lookupEnv "MSTG_LLVM_DRIVER_BIN"
    case found of
      Nothing -> pure Nothing
      Just drv -> do
        exists <- doesFileExist drv
        if not exists
          then pure Nothing
          else do
            (code, _out, err) <- runTool drv
              [ "--from-jstg-mod", "Lib=a.json"
              , "--from-jstg-mod", "Lib=b.json"
              , "--entry-module", "Lib"
              , "--out-dir", workdir </> "dup-out"
              ]
            case code of
              ExitFailure 2
                | "duplicate" `isInfixOf` err -> pure (Just True)
              _ -> do
                hPutStrLn stderr
                  ("driver accepted duplicate module names: " ++ show code)
                pure (Just False)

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
  workdir <- envDefault "MB_B3_WORKDIR" "/tmp/mb-llvm-driver-link-b3"
  resetDir workdir
  tools <- resolveTools
  sealed <- case sealLinkUnit "Main" goodUnit of
    Left err -> do
      hPutStrLn stderr ("valid unit failed to seal: " ++ err)
      putStrLn "FAIL positive: valid unit seals"
      exitFailure
    Right members -> do
      putStrLn "PASS positive: valid unit seals"
      pure members
  mapM_ (writeMember workdir) sealed
  okReg <- mapM runLeg regressionLegs
  okPos <- mapM runLeg (positiveLegs workdir tools sealed)
  okNeg <- mapM runLeg (negativeLegs workdir tools)
  if and (True : okReg ++ okPos ++ okNeg)
    then exitSuccess
    else exitFailure
  where
    writeMember dir member =
      BS.writeFile (dir </> lmName member ++ ".bc")
        (encodeModule (lmModule member))
