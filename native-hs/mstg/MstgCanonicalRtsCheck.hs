-- SPDX-License-Identifier: Apache-2.0
-- | Canonical @ghcjvm.rts.*@ end-to-end check (Track H, Slice 1).
--
-- Proves the in-tree MSTG 3.0 consolidation targets ONE canonical JVM
-- RTS ABI:
--
-- * Pure legs (no tools): the 'JvmRtsAbi' selector (parse\/render\/
--   default\/conflicts), the 12-owner canonical production contract
--   cross-checked against the 'ModuleFastPathMethods' single source of
--   truth, the embedding gate (@bridge@ embeds @bridge\/rt@,
--   @production@ embeds nothing), the @assertNoBridgeRt@ gate both
--   ways, the general-purpose 'MstgOpt' pass inventory (zero
--   benchmark-specific names), and every new driver flag
--   (@--rts-abi@, @--reuse-abi@, @--regen-codegen@, @--pure-th=@)
--   through 'parseDriverArgs', 'parseInTreeFlags', and
--   'parseCliFlags' (accept plus fail-closed conflicts\/refusals).
-- * Kernel legs (GHC API + native oracle + Temurin 25): real @.hs@
--   kernels compile @GHC -> StgToMstg -> MstgOpt -> canonical
--   ghcjvm.rts.* ClassFile v69@ under a poisoned @PATH@ (zero
--   @java@\/@javac@\/@python@ at compile time, 'INV-COMP-006'), then
--   execute live on the production RTS with byte-identical stdout
--   versus native @ghc-9.14@ and ZERO @bridge\/rt@ classes (class
--   bytes, @javap@, and jar listing).
-- * Driver legs (@--cli@ unified @\<triple\>-ghc@ binary):
--   @--rts-abi@ end to end (production jar live on the RTS, bridge
--   jar self-contained on plain @java@), flag conflicts\/refusals,
--   @--pure-th=@ expand\/gate plus the cross-target proof table,
--   @--help@\/completions coverage, and the @--regen-codegen@
--   daemon-cache bypass against @--daemon-status@ counters.
--
-- Run (on @aarch64-darwin-3.lan@):
--
-- @
-- check --cli BIN --rts-classes DIR --native-ghc BIN [--java BIN]
--   [--javap BIN] [--tmp DIR] [--keep-tmp] [--programs tag,...]
-- @
module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, nub, sort)
import qualified Data.ByteString as BS
import System.Directory
  ( Permissions (..)
  , copyFile
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getPermissions
  , getTemporaryDirectory
  , removeDirectoryRecursive
  , setPermissions
  )
import System.Environment (getArgs, lookupEnv, setEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, stderr, stdout)
import System.Posix.Files (setFileMode)
import System.Process (proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)

import JarWriter (ZipEntryRaw (..), readZipEntriesRaw)
import JvmProductionLower
  ( ProductionProgram (..)
  , lowerProductionModule
  , productionCodeClass
  , productionHostClass
  , productionMainClass
  , productionJar
  )
import JvmRtsAbi
  ( RtsAbi (..)
  , assertNoBridgeRt
  , defaultRtsAbi
  , isBridgeRtClass
  , knownRtsAbis
  , parseRtsAbi
  , productionOwnerFor
  , productionRtsOwnerNames
  , productionRtsOwners
  , renderRtsAbi
  , rtsAbiEmbeddedClasses
  )
import MstgDriverPipeline (DriverOptions (..), knownPassNames, parseDriverArgs, resolvePasses)
import MstgOpt (defaultPipeline, passName)
import ModuleFastPathMethods (applyBootstrapOwner, importBootstrapOwner)
import UnifiedCliFlags (CliFlags (..), PureThMode (..), parseCliFlags, parsePureThMode)
import UnifiedInTreePipeline
  ( InTreeOptions (..)
  , InTreeToolchain (..)
  , applyInTreeOpt
  , compileInTreeModules
  , defaultInTreeOptions
  , parseInTreeFlags
  )

-- ---------------------------------------------------------------------------
-- Tally harness
-- ---------------------------------------------------------------------------

data Tally = Tally !Int !Int

newTally :: IO (IORef Tally)
newTally = newIORef (Tally 0 0)

check :: IORef Tally -> String -> Bool -> IO ()
check ref name ok = do
  atomicModifyIORef' ref (\(Tally t f) -> (Tally (t + 1) (if ok then f else f + 1), ()))
  unless ok (putStrLn ("FAIL " ++ name))

checkEq :: (Eq a, Show a) => IORef Tally -> String -> a -> a -> IO ()
checkEq ref name want got =
  check ref (name ++ " (want " ++ show want ++ ", got " ++ show got ++ ")") (want == got)

-- ---------------------------------------------------------------------------
-- CLI
-- ---------------------------------------------------------------------------

checkUsage :: String
checkUsage = unlines
  [ "usage: mstg-canonical-rts-check --cli BIN --rts-classes DIR --native-ghc BIN"
  , "         [--java BIN] [--javap BIN] [--tmp DIR] [--keep-tmp] [--programs tag,...]"
  ]

flagValue :: String -> [String] -> Maybe String
flagValue _ [] = Nothing
flagValue flag (x : rest)
  | (name, '=' : value) <- break (== '=') x, name == flag = Just value
  | x == flag = case rest of
      (value : _) | not (take 1 value == "-") -> Just value
      _ -> flagValue flag rest
  | otherwise = flagValue flag rest

hasFlag :: String -> [String] -> Bool
hasFlag flag args = flag `elem` args

-- ---------------------------------------------------------------------------
-- Context
-- ---------------------------------------------------------------------------

data Ctx = Ctx
  { cxRef :: IORef Tally
  , cxCli :: FilePath
  , cxRtsClasses :: FilePath
  , cxNativeGhc :: FilePath
  , cxJava :: FilePath
  , cxJavap :: FilePath
  , cxWork :: FilePath
  }

-- ---------------------------------------------------------------------------
-- Kernel corpus: real Haskell integer kernels
-- ---------------------------------------------------------------------------

-- | @(tag, expression)@: boxed-@Int@ programs over 'Prelude' plus
-- 'Data.Bits'. Expected stdout is the decimal rendering plus newline.
kernels :: [(String, String)]
kernels =
  [ ("const42", "42")
  , ("add", "40 + 2")
  , ("muladd", "7 * 6 + 1")
  , ("lets", "let x = 100 in let y = x + 23 in y * 2")
  , ("negdiv", "quot (negate (100 - 250)) 3")
  , ("bits", "(255 .&. 15) .|. shiftL 1 6")
  ]

-- | Kernel wrapped for the in-tree GHC-API leg: GHC's loader demands a
-- valid @main :: IO ()@ in the loaded module, so the kernel lives in a
-- @kernel :: Int@ binding of a non-@Main@ module (no @main@ binding at
-- all, hence no entry-point check) while the oracle @main@ proves the
-- same expression prints identically under native GHC.
kernelGhcHs :: String -> String
kernelGhcHs expr = unlines
  [ "module K where"
  , "import Data.Bits"
  , "kernel :: Int"
  , "kernel = " ++ expr
  ]

-- | Kernel with explicit imports (the unified driver legs use the
-- import-free Prelude-only spelling; the GHC-API legs use
-- @Data.Bits@).
kernelHsWith :: [String] -> String -> String
kernelHsWith imports expr = unlines
  ([ "module Main where" ] ++ imports ++
  [ "main :: Int"
  , "main = " ++ expr
  ])

oracleHs :: String -> String
oracleHs expr = unlines
  [ "module Main where"
  , "import Data.Bits"
  , "main :: IO ()"
  , "main = print (" ++ expr ++ " :: Int)"
  ]

-- ---------------------------------------------------------------------------
-- Process helpers
-- ---------------------------------------------------------------------------

-- | Run a tool with a wall-clock bound. 'Nothing' is a timeout and
-- fails the named assertion.
runBounded :: IORef Tally -> String -> Int -> FilePath -> [String] -> IO (Maybe (ExitCode, String, String))
runBounded ref name secs bin args = do
  res <- try (timeout (secs * 1000000) (readCreateProcessWithExitCode (proc bin args) "")) :: IO (Either SomeException (Maybe (ExitCode, String, String)))
  case res of
    Left ex -> do
      check ref (name ++ ": spawn failed: " ++ show ex) False
      return Nothing
    Right Nothing -> do
      check ref (name ++ ": timed out") False
      return Nothing
    Right (Just triple) -> return (Just triple)

-- | Failing shims for every tool the compile-time path must never
-- consult ('INV-COMP-006'): @java@, @javac@, @javap@, @jar@,
-- @python@, @dotnet@, @wasmtime@. The C toolchain stays on @PATH@
-- (it is not the audit target here).
poisonPath :: IO String
poisonPath = do
  tmp <- getTemporaryDirectory
  let shimDir = tmp </> "wo-nofib-h-shims"
  createDirectoryIfMissing True shimDir
  forM_ ["java", "javac", "javap", "jar", "python", "python3", "dotnet", "wasmtime"] $ \tool -> do
    let shim = shimDir </> tool
    writeFile shim "#!/bin/sh\necho \"poisoned: $0\" >&2\nexit 99\n"
    perms <- getPermissions shim
    setPermissions shim (perms {executable = True})
  oldPath <- lookupEnv "PATH"
  return (shimDir ++ ":" ++ maybe "/usr/bin:/bin" id oldPath)

-- | Run an action with the poisoned @PATH@ installed, restoring the
-- original afterwards.
withPoisonedPath :: IO a -> IO a
withPoisonedPath action = do
  old <- lookupEnv "PATH"
  poisoned <- poisonPath
  setEnv "PATH" poisoned
  result <- action
  case old of
    Just p -> setEnv "PATH" p
    Nothing -> return ()
  return result

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
  where
    isSpace c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

-- ---------------------------------------------------------------------------
-- Pure legs: selector, contract, gates, opt inventory, flag parsing
-- ---------------------------------------------------------------------------

pureLegs :: Ctx -> IO ()
pureLegs ctx = do
  let ref = cxRef ctx
  putStrLn "-- rts-abi selector --"
  checkEq ref "rts-abi:default" RtsAbiBridge defaultRtsAbi
  checkEq ref "rts-abi:known" ["bridge", "production"] knownRtsAbis
  checkEq ref "rts-abi:parse-bridge" (Right RtsAbiBridge) (parseRtsAbi "bridge")
  checkEq ref "rts-abi:parse-production" (Right RtsAbiProduction) (parseRtsAbi "production")
  check ref "rts-abi:refuse-empty" (either (const True) (const False) (parseRtsAbi ""))
  check ref "rts-abi:refuse-toy" (either (const True) (const False) (parseRtsAbi "toy"))
  checkEq ref "rts-abi:render-roundtrip" (Right RtsAbiProduction) (parseRtsAbi (renderRtsAbi RtsAbiProduction))
  checkEq ref "rts-abi:render-bridge" "bridge" (renderRtsAbi RtsAbiBridge)
  putStrLn "-- canonical contract --"
  checkEq ref "contract:size" 12 (length productionRtsOwners)
  checkEq ref "contract:roles-distinct" 12 (length (nub (map fst productionRtsOwners)))
  checkEq ref "contract:owners-distinct" 12 (length (nub (map snd productionRtsOwners)))
  checkEq ref "contract:owners-match-names" (sort productionRtsOwnerNames) (sort (map snd productionRtsOwners))
  checkEq ref "contract:apply-bootstrap" (Right applyBootstrapOwner) (productionOwnerFor "apply-bootstrap")
  checkEq ref "contract:import-bootstrap" (Right importBootstrapOwner) (productionOwnerFor "import-bootstrap")
  check ref "contract:refuse-unknown-role" (either (const True) (const False) (productionOwnerFor "rts-toy"))
  forM_ productionRtsOwnerNames $ \owner -> do
    have <- doesFileExist (cxRtsClasses ctx </> owner ++ ".class")
    check ref ("contract:class-present:" ++ owner) have
  check ref "contract:no-bridge-owner" (not (any isBridgeRtClass productionRtsOwnerNames))
  putStrLn "-- embedding gate --"
  let bridgeEmbedded = rtsAbiEmbeddedClasses RtsAbiBridge
      prodEmbedded = rtsAbiEmbeddedClasses RtsAbiProduction
  check ref "embed:bridge-nonempty" (not (null bridgeEmbedded))
  check ref "embed:bridge-all-toy" (all (isBridgeRtClass . fst) bridgeEmbedded)
  checkEq ref "embed:production-empty" [] prodEmbedded
  check ref "gate:bridge-refused-as-production" (either (const True) (const False) (assertNoBridgeRt bridgeEmbedded))
  check ref "gate:production-clean" (assertNoBridgeRt prodEmbedded == Right ())
  check ref "gate:isBridgeRt-positive" (isBridgeRtClass "bridge/rt/Thunk")
  check ref "gate:isBridgeRt-negative" (not (isBridgeRtClass "ghcjvm/rts/Thunk"))
  putStrLn "-- mstg-opt general-purpose inventory --"
  check ref "opt:known-nonempty" (not (null knownPassNames))
  let banned = ["nofib", "bench", "pidigits", "tak", "fib", "spectral", "shootout", "nqueens", "queens"]
      hasBanned name = any (`isInfixOf` name) banned
  check ref "opt:no-benchmark-passes" (not (any hasBanned knownPassNames))
  case resolvePasses Nothing of
    Left why -> check ref ("opt:default-pipeline: " ++ why) False
    Right passes -> do
      checkEq ref "opt:default-is-12pass" 12 (length passes)
      checkEq ref "opt:default-names" (map passName defaultPipeline) (map passName passes)
  case resolvePasses (Just ["all"]) of
    Left why -> check ref ("opt:all: " ++ why) False
    Right passes -> checkEq ref "opt:all-is-default" (map passName defaultPipeline) (map passName passes)
  check ref "opt:refuse-unknown-pass" (either (const True) (const False) (resolvePasses (Just ["nofib-super"])))
  putStrLn "-- driver flag parsing --"
  case parseDriverArgs ["--rts-abi=production", "A.mstg"] of
    Left why -> check ref ("driver:parse-rts-abi: " ++ why) False
    Right (opts, _) -> checkEq ref "driver:rts-abi-production" RtsAbiProduction (drvRtsAbi opts)
  case parseDriverArgs ["--rts-abi=bogus", "A.mstg"] of
    Left _ -> check ref "driver:refuse-bogus-rts-abi" True
    Right _ -> check ref "driver:refuse-bogus-rts-abi" False
  case parseDriverArgs ["--rts-abi", "A.mstg"] of
    Left _ -> check ref "driver:refuse-bare-rts-abi" True
    Right _ -> check ref "driver:refuse-bare-rts-abi" False
  case parseInTreeFlags ["--rts-abi=production", "--reuse-abi", "A.hs"] of
    Left why -> check ref ("intree:parse: " ++ why) False
    Right (opts, _) -> do
      checkEq ref "intree:rts-abi" RtsAbiProduction (itoRtsAbi opts)
      check ref "intree:reuse" (itoReuseAbi opts)
  case parseInTreeFlags ["--reuse-abi", "--regen-codegen", "A.hs"] of
    Left _ -> check ref "intree:refuse-reuse-plus-regen" True
    Right _ -> check ref "intree:refuse-reuse-plus-regen" False
  case parseInTreeFlags ["--regen-codegen", "A.hs"] of
    Left why -> check ref ("intree:regen: " ++ why) False
    Right (opts, _) -> check ref "intree:regen" (itoRegenCodegen opts)
  case parseCliFlags ["--rts-abi", "production", "--pure-th=expand", "--pure-th-target", "T", "A.hs"] of
    Left why -> check ref ("cli:parse: " ++ why) False
    Right flags -> do
      checkEq ref "cli:rts-abi" RtsAbiProduction (flagRtsAbi flags)
      check ref "cli:pure-th" (flagPureTh flags == Just PureThExpand)
      checkEq ref "cli:pure-th-target" (Just "T") (flagPureThTarget flags)
  case parseCliFlags ["--reuse-abi", "--regen-codegen"] of
    Left _ -> check ref "cli:refuse-reuse-plus-regen" True
    Right _ -> check ref "cli:refuse-reuse-plus-regen" False
  case parseCliFlags ["--rts-abi=toy"] of
    Left _ -> check ref "cli:refuse-bogus-rts-abi" True
    Right _ -> check ref "cli:refuse-bogus-rts-abi" False
  case parseCliFlags ["--pure-th=bogus"] of
    Left _ -> check ref "cli:refuse-bogus-pure-th" True
    Right _ -> check ref "cli:refuse-bogus-pure-th" False
  case parseCliFlags ["--pure-th"] of
    Left _ -> check ref "cli:refuse-bare-pure-th" True
    Right _ -> check ref "cli:refuse-bare-pure-th" False
  check ref "cli:pure-th-modes" (parsePureThMode "expand" /= parsePureThMode "check-hermetic")

-- ---------------------------------------------------------------------------
-- Kernel legs: GHC -> StgToMstg -> MstgOpt -> production ClassFile v69,
-- live on the production RTS, byte-identical to native
-- ---------------------------------------------------------------------------

-- | Native oracle: compile the oracle program with the pinned native
-- GHC and run it. Returns stdout on success.
nativeOracle :: Ctx -> String -> String -> IO (Maybe String)
nativeOracle ctx tag expr = do
  let ref = cxRef ctx
      dir = cxWork ctx </> "oracle" </> tag
  createDirectoryIfMissing True dir
  writeFile (dir </> "Main.hs") (oracleHs expr)
  built <- runBounded ref ("oracle:build:" ++ tag) 180 (cxNativeGhc ctx)
    ["-O1", "-o", dir </> "oracle", dir </> "Main.hs"]
  case built of
    Just (ExitSuccess, _, _) -> do
      ran <- runBounded ref ("oracle:run:" ++ tag) 60 (dir </> "oracle") []
      case ran of
        Just (ExitSuccess, out, _) -> return (Just out)
        Just (code, _, err) -> do
          check ref ("oracle:run-exit:" ++ tag ++ " (" ++ show code ++ "): " ++ take 200 err) False
          return Nothing
        Nothing -> return Nothing
    Just (code, _, err) -> do
      check ref ("oracle:build-exit:" ++ tag ++ " (" ++ show code ++ "): " ++ take 300 err) False
      return Nothing
    Nothing -> return Nothing

-- | Compile one kernel through the in-tree pipeline
-- (@GHC -> StgToMstg -> MstgOpt@) under a poisoned @PATH@, lower it
-- to the canonical production program, and assert the structure
-- (magic, v69, zero @bridge\/rt@, production owners, @StackMapTable@
-- on the dispatching method).
compileKernel :: Ctx -> InTreeToolchain -> String -> String -> IO (Maybe (ProductionProgram, FilePath))
compileKernel ctx toolchain tag expr = do
  let ref = cxRef ctx
      dir = cxWork ctx </> "kernels" </> tag
  createDirectoryIfMissing True dir
  mMod <- withPoisonedPath $
    compileInTreeModules toolchain dir [("K.hs", kernelGhcHs expr)]
  eMods <- case mMod of
    Left why -> do
      check ref ("kernel:stg-to-mstg:" ++ tag ++ ": " ++ take 300 why) False
      return Nothing
    Right pairs -> return (Just pairs)
  case eMods of
    Nothing -> return Nothing
    Just pairs -> case lookup "K" pairs of
      Nothing -> do
        check ref ("kernel:no-main:" ++ tag) False
        return Nothing
      Just mm -> case applyInTreeOpt defaultInTreeOptions mm of
        Left why -> do
          check ref ("kernel:opt:" ++ tag ++ ": " ++ take 300 why) False
          return Nothing
        Right (_, post) -> case lowerProductionModule post "kernel" of
          Left why -> do
            check ref ("kernel:lower:" ++ tag ++ ": " ++ take 300 why) False
            return Nothing
          Right prog -> do
            -- Guest and host are separate classes (see Note
            -- [Loader Compatibility of the Slice-1 Code Class] in
            -- JvmProductionLower): the guest Code class is
            -- Loader-checkable and references no Dispatcher/host
            -- owners; the $Host launcher (the main class) carries
            -- Dispatcher dispatch and the StackMapTable.
            let guestCls = productionCodeClass post
                hostCls = productionHostClass post
            checkEq ref ("kernel:guest-class:" ++ tag) "mstg/prod/K" guestCls
            checkEq ref ("kernel:host-class:" ++ tag) "mstg/prod/K$Host" hostCls
            checkEq ref ("kernel:main-class:" ++ tag) hostCls (productionMainClass post)
            checkEq ref ("kernel:prod-main:" ++ tag) hostCls (prodMainClass prog)
            checkEq ref ("kernel:two-class:" ++ tag) 2 (length (prodClasses prog))
            case (lookup guestCls (prodClasses prog), lookup hostCls (prodClasses prog)) of
              (Just bytes, Just hostBytes) -> do
                let magic = BS.take 4 bytes
                checkEq ref ("kernel:magic:" ++ tag) (BS.pack [0xCA, 0xFE, 0xBA, 0xBE]) magic
                let ver = BS.take 4 (BS.drop 4 bytes)
                checkEq ref ("kernel:version-v69:" ++ tag) (BS.pack [0, 0, 0, 69]) ver
                check ref ("kernel:guest-no-bridge-rt:" ++ tag) (not (hasBridge bytes))
                check ref ("kernel:host-no-bridge-rt:" ++ tag) (not (hasBridge hostBytes))
                check ref ("kernel:guest-refs-code:" ++ tag) (hasSub bytes "ghcjvm/rts/Code")
                check ref ("kernel:guest-refs-info:" ++ tag) (hasSub bytes "ghcjvm/rts/Info")
                check ref ("kernel:guest-refs-fiber:" ++ tag) (hasSub bytes "ghcjvm/rts/Fiber")
                check ref ("kernel:guest-no-dispatcher:" ++ tag) (not (hasSub bytes "ghcjvm/rts/Dispatcher"))
                check ref ("kernel:guest-no-system:" ++ tag) (not (hasSub bytes "java/lang/System"))
                check ref ("kernel:host-refs-dispatcher:" ++ tag) (hasSub hostBytes "ghcjvm/rts/Dispatcher")
                check ref ("kernel:host-has-smt:" ++ tag) (hasSub hostBytes "StackMapTable")
                check ref ("kernel:prod-gate:" ++ tag) (assertNoBridgeRt (prodClasses prog) == Right ())
                case productionJar prog of
                  Left why -> do
                    check ref ("kernel:jar:" ++ tag ++ ": " ++ take 200 why) False
                    return Nothing
                  Right jar -> do
                    let jarPath = dir </> tag ++ ".jar"
                    BS.writeFile jarPath jar
                    check ref ("kernel:jar-nonempty:" ++ tag) (not (BS.null jar))
                    return (Just (prog, jarPath))
              _ -> do
                check ref ("kernel:guest-host-pair:" ++ tag) False
                return Nothing
  where
    hasBridge bytes = hasSub bytes "bridge/rt/"
    hasSub bytes needle =
      let text = map (toEnum . fromEnum) (BS.unpack bytes) :: String
      in needle `isInfixOf` text

-- | @javap -v -c@ structural proof, guest and host separately: the
-- guest extends the production @Code@ hierarchy, runs on a @Fiber@,
-- and references no toy runtime and no host owners; the host
-- launcher carries @main@ and the @Dispatcher@ call.
javapLeg :: Ctx -> String -> FilePath -> String -> String -> IO ()
javapLeg ctx tag jarPath guestDot hostDot = do
  let ref = cxRef ctx
  guest <- runBounded ref ("javap-guest:" ++ tag) 60 (cxJavap ctx) ["-v", "-c", "-cp", jarPath, guestDot]
  case guest of
    Just (ExitSuccess, text, _) -> do
      check ref ("javap:guest-code:" ++ tag) ("ghcjvm/rts/Code" `isInfixOf` text)
      check ref ("javap:guest-run-fiber:" ++ tag) ("run(int, ghcjvm.rts.Fiber)" `isInfixOf` text)
      check ref ("javap:guest-no-bridge:" ++ tag) (not ("bridge/rt" `isInfixOf` text))
      check ref ("javap:guest-no-dispatcher:" ++ tag) (not ("ghcjvm/rts/Dispatcher" `isInfixOf` text))
    Just (code, _, err) -> check ref ("javap:guest-exit:" ++ tag ++ " (" ++ show code ++ "): " ++ take 200 err) False
    Nothing -> return ()
  host <- runBounded ref ("javap-host:" ++ tag) 60 (cxJavap ctx) ["-v", "-c", "-cp", jarPath, hostDot]
  case host of
    Just (ExitSuccess, text, _) -> do
      check ref ("javap:host-main:" ++ tag) ("main(java.lang.String[])" `isInfixOf` text)
      check ref ("javap:host-dispatcher:" ++ tag) ("ghcjvm/rts/Dispatcher" `isInfixOf` text)
      check ref ("javap:host-no-bridge:" ++ tag) (not ("bridge/rt" `isInfixOf` text))
    Just (code, _, err) -> check ref ("javap:host-exit:" ++ tag ++ " (" ++ show code ++ "): " ++ take 200 err) False
    Nothing -> return ()

-- | Live leg: run the production jar on the production RTS classes
-- and compare stdout byte-for-byte with the native oracle.
liveLeg :: Ctx -> String -> String -> FilePath -> String -> IO ()
liveLeg ctx tag expr jarPath mainDot = do
  let ref = cxRef ctx
  want <- nativeOracle ctx tag expr
  case want of
    Nothing -> return ()
    Just expected -> do
      got <- runBounded ref ("live:" ++ tag) 120 (cxJava ctx)
        ["-cp", cxRtsClasses ctx ++ ":" ++ jarPath, mainDot]
      case got of
        Just (ExitSuccess, out, _) ->
          checkEq ref ("live:stdout-identical:" ++ tag) expected out
        Just (code, _, err) ->
          check ref ("live:exit:" ++ tag ++ " (" ++ show code ++ "): " ++ take 300 err) False
        Nothing -> return ()

-- ---------------------------------------------------------------------------
-- Driver legs: the unified <triple>-ghc entrypoint end to end
-- ---------------------------------------------------------------------------

-- | Stage a one-target bindist: the checked binary copied to its
-- bound program name with the executable bit set.
stageBindist :: Ctx -> IO FilePath
stageBindist ctx = do
  let ref = cxRef ctx
      dir = cxWork ctx </> "bindist"
      prog = dir </> "jvm-unknown-java25-ghc"
  createDirectoryIfMissing True dir
  copyFile (cxCli ctx) prog
  perms <- getPermissions prog
  setPermissions prog (perms {executable = True})
  have <- doesFileExist prog
  check ref "bindist:staged" have
  return prog

-- | Run the staged driver, returning @(exit, stdout, stderr)@.
runDriver :: Ctx -> FilePath -> [String] -> IO (Maybe (ExitCode, String, String))
runDriver ctx prog args = runBounded (cxRef ctx) ("driver:" ++ unwords args) 300 prog args

-- | Production and bridge link legs: link two Prelude-only kernels
-- through the unified driver and prove the jars.
linkLegs :: Ctx -> FilePath -> IO ()
linkLegs ctx prog = do
  let ref = cxRef ctx
  -- The driver legs parse through the DeclSCC surface subset (infix
  -- @+ - * == \/= < <= > >=@ over literals/let/if/case only: no Prelude
  -- functions, hence no @quot@/@negate@), while the 'kernels' GHC-API
  -- leg above covers those through real GHC.
  forM_ [("lets", "let x = 100 in let y = x + 23 in y * 2"), ("sub", "100 - 250")] $ \(tag, expr) -> do
    let dir = cxWork ctx </> "drvlink" </> tag
    createDirectoryIfMissing True dir
    writeFile (dir </> "K.hs") (kernelHsWith [] expr)
    -- Production: canonical jar, live on the production RTS. The
    -- class name derives from the merged module; only the canonical
    -- @mstg\/prod@ placement and the absence of @bridge\/rt@ are pinned.
    out <- runDriver ctx prog ["--rts-abi=production", dir </> "K.hs", "-o", dir </> "k.jar"]
    case out of
      Just (ExitSuccess, _, _) -> do
        jarBytes <- BS.readFile (dir </> "k.jar")
        case readZipEntriesRaw jarBytes of
          Left why -> check ref ("drvlink:jar-list:" ++ tag ++ ": " ++ take 200 why) False
          Right entries -> do
            let paths = sort (map zerPath entries)
                hosts = [p | p <- paths, "$Host.class" `isSuffixOf` p]
                guests = [p | p <- paths, not ("$Host.class" `isSuffixOf` p)]
            check ref ("drvlink:jar-guest-host-pair:" ++ tag)
              (length paths == 2 && length hosts == 1 && length guests == 1)
            case (guests, hosts) of
              ([clsPath], [hostPath]) -> do
                check ref ("drvlink:jar-canonical:" ++ tag)
                  ("mstg/prod/" `isPrefixOf` clsPath && ".class" `isSuffixOf` clsPath
                   && dropHostSuffix (take (length hostPath - length ".class") hostPath)
                      == take (length clsPath - length ".class") clsPath)
                check ref ("drvlink:jar-no-bridge:" ++ tag) (not (any ("bridge/rt" `isInfixOf`) paths))
                let mainDot = map dotForSlash (take (length hostPath - length ".class") hostPath)
                want <- nativeOracle ctx ("drv-" ++ tag) expr
                case want of
                  Nothing -> return ()
                  Just expected -> do
                    got <- runBounded ref ("drvlink:live:" ++ tag) 120 (cxJava ctx)
                      ["-cp", cxRtsClasses ctx ++ ":" ++ dir </> "k.jar", mainDot]
                    case got of
                      Just (ExitSuccess, actual, _) ->
                        checkEq ref ("drvlink:stdout-identical:" ++ tag) expected actual
                      Just (code, _, err) ->
                        check ref ("drvlink:live-exit:" ++ tag ++ " (" ++ show code ++ "): " ++ take 300 err) False
                      Nothing -> return ()
              _ -> check ref ("drvlink:jar-guest-host-pair:" ++ tag) False
      Just (code, _, err) ->
        check ref ("drvlink:exit:" ++ tag ++ " (" ++ show code ++ "): " ++ take 300 err) False
      Nothing -> return ()
    -- Bridge default: self-contained jar, runs on plain java. The
    -- main class is @bridge/<unit>Main@ ('MstgToJvmClass.jvmMainClassName';
    -- the DeclSCC frontend names the merged module @Unit@), discovered
    -- from the jar listing rather than hardcoded from the file name.
    outB <- runDriver ctx prog [dir </> "K.hs", "-o", dir </> "b.jar"]
    case outB of
      Just (ExitSuccess, _, _) -> do
        jarB <- BS.readFile (dir </> "b.jar")
        case bridgeMainClass jarB of
          Left why -> check ref ("drvlink:bridge-main:" ++ tag ++ ": " ++ take 200 why) False
          Right mainDot -> do
            wantB <- nativeOracle ctx ("drv-b-" ++ tag) expr
            case wantB of
              Nothing -> return ()
              Just expected -> do
                gotB <- runBounded ref ("drvlink:bridge-live:" ++ tag) 120 (cxJava ctx)
                  ["-cp", dir </> "b.jar", mainDot]
                case gotB of
                  Just (ExitSuccess, actual, _) ->
                    checkEq ref ("drvlink:bridge-stdout:" ++ tag) expected actual
                  Just (code, _, err) ->
                    check ref ("drvlink:bridge-exit:" ++ tag ++ " (" ++ show code ++ "): " ++ take 300 err) False
                  Nothing -> return ()
      Just (code, _, err) ->
        check ref ("drvlink:bridge-link:" ++ tag ++ " (" ++ show code ++ "): " ++ take 300 err) False
      Nothing -> return ()
  where
    bridgeMainClass jarB = case readZipEntriesRaw jarB of
      Left why -> Left ("jar list failed: " ++ why)
      Right entries ->
        let mains = sort
              [ take (length p - length ".class") p
              | p <- map zerPath entries
              , "bridge/" `isPrefixOf` p
              , "Main.class" `isSuffixOf` p
              , not ("$" `isInfixOf` p)
              , not ("bridge/rt/" `isPrefixOf` p)
              ]
        in case mains of
          [clsPath] -> Right (map dotForSlash clsPath)
          _ -> Left ("want one bridge main, got: " ++ show (take 5 mains))

-- | Guest binary name for a production program: its host main
-- class (@<guest>$Host@) without the @$Host@ suffix.
dropHostSuffix :: String -> String
dropHostSuffix name
  | "$Host" `isSuffixOf` name = take (length name - length "$Host") name
  | otherwise = name

-- | Binary-name separator to dotted class name.
dotForSlash :: Char -> Char
dotForSlash c = if c == '/' then '.' else c

-- | Flag conflict and refusal legs through the driver binary.
refusalLegs :: Ctx -> FilePath -> IO ()
refusalLegs ctx prog = do
  let ref = cxRef ctx
      dir = cxWork ctx </> "refusals"
  createDirectoryIfMissing True dir
  writeFile (dir </> "K.hs") (kernelHsWith [] "40 + 2")
  let bad name args = do
        out <- runDriver ctx prog args
        case out of
          Just (ExitFailure _, _, _) -> check ref ("refuse:" ++ name) True
          Just (ExitSuccess, _, _) -> check ref ("refuse:" ++ name ++ " (linked but must refuse)") False
          Nothing -> return ()
  bad "reuse-plus-regen" ["--reuse-abi", "--regen-codegen", dir </> "K.hs", "-o", dir </> "x.jar"]
  bad "bogus-rts-abi" ["--rts-abi=toy", dir </> "K.hs", "-o", dir </> "x.jar"]
  bad "bare-pure-th" ["--pure-th"]
  bad "bogus-pure-th" ["--pure-th=bogus", dir </> "K.hs"]
  bad "pure-th-multi-input" ["--pure-th=expand", dir </> "K.hs", dir </> "K.hs"]

-- | PureTH legs: expand with the cross-target proof table, gate
-- clean and refused.
pureThLegs :: Ctx -> FilePath -> IO ()
pureThLegs ctx prog = do
  let ref = cxRef ctx
      dir = cxWork ctx </> "pureth"
  createDirectoryIfMissing True dir
  writeFile (dir </> "eval.sp") "$(6 * 7 + 1)"
  writeFile (dir </> "clean.sp") "[d| f x = x + 1 |]"
  writeFile (dir </> "dirty.sp") "[d| f x = runIO x |]"
  out <- runDriver ctx prog ["--pure-th=expand", dir </> "eval.sp"]
  case out of
    Just (ExitSuccess, stdoutText, stderrText) -> do
      checkEq ref "pureth:expand-stdout" "43\n" stdoutText
      check ref "pureth:proof-table" ("43" `isInfixOf` stderrText)
    Just (code, _, err) -> check ref ("pureth:expand-exit (" ++ show code ++ "): " ++ take 200 err) False
    Nothing -> return ()
  outClean <- runDriver ctx prog ["--pure-th=check-hermetic", dir </> "clean.sp"]
  case outClean of
    Just (ExitSuccess, stdoutText, _) ->
      checkEq ref "pureth:gate-clean" "hermetic: clean\n" stdoutText
    Just (code, _, err) -> check ref ("pureth:gate-clean-exit (" ++ show code ++ "): " ++ take 200 err) False
    Nothing -> return ()
  outDirty <- runDriver ctx prog ["--pure-th=check-hermetic", dir </> "dirty.sp"]
  case outDirty of
    Just (ExitFailure _, _, errText) ->
      check ref "pureth:gate-refused" (not (null errText))
    Just (ExitSuccess, _, _) -> check ref "pureth:gate-refused (accepted but must refuse)" False
    Nothing -> return ()

-- | One-shot reuse legs: @--reuse-abi@ skips byte-identical object
-- rewrites and reports @1\/1 up-to-date@; @--regen-codegen@ forces
-- re-emission and reports @0\/1 up-to-date (1 emitted)@.
reuseLegs :: Ctx -> FilePath -> IO ()
reuseLegs ctx prog = do
  let ref = cxRef ctx
      dir = cxWork ctx </> "reuse"
      obj = dir </> "K.mstg"
  createDirectoryIfMissing True dir
  writeFile (dir </> "K.hs") (kernelHsWith [] "7 * 6 + 1")
  let compile args = runDriver ctx prog (["-c", dir </> "K.hs", "-o", obj] ++ args)
  plain <- compile []
  case plain of
    Just (ExitSuccess, _, errText) -> do
      check ref "reuse:plain-exit" True
      check ref "reuse:plain-quiet" (not ("reuse-abi" `isInfixOf` errText))
    Just (code, _, err) -> check ref ("reuse:plain-exit (" ++ show code ++ "): " ++ take 200 err) False
    Nothing -> return ()
  have1 <- doesFileExist obj
  check ref "reuse:plain-object" have1
  second <- compile ["--reuse-abi"]
  case second of
    Just (ExitSuccess, _, errText) ->
      check ref "reuse:second-reuses" ("1/1 up-to-date" `isInfixOf` errText)
    Just (code, _, err) -> check ref ("reuse:second-exit (" ++ show code ++ "): " ++ take 200 err) False
    Nothing -> return ()
  third <- compile ["--regen-codegen"]
  case third of
    Just (ExitSuccess, _, errText) ->
      check ref "reuse:regen-reemits" ("0/1 up-to-date (1 emitted)" `isInfixOf` errText)
    Just (code, _, err) -> check ref ("reuse:regen-exit (" ++ show code ++ "): " ++ take 200 err) False
    Nothing -> return ()

-- | Help and completion coverage for the new surface.
helpLegs :: Ctx -> FilePath -> IO ()
helpLegs ctx prog = do
  let ref = cxRef ctx
  out <- runDriver ctx prog ["--help"]
  case out of
    Just (ExitSuccess, text, _) -> forM_ ["--rts-abi", "--pure-th", "--reuse-abi", "--regen-codegen"] $ \flag ->
      check ref ("help:contains:" ++ flag) (flag `isInfixOf` text)
    Just (code, _, err) -> check ref ("help:exit (" ++ show code ++ "): " ++ take 200 err) False
    Nothing -> return ()
  outW <- runDriver ctx prog ["--complete-word", "--rts"]
  case outW of
    Just (ExitSuccess, text, _) -> check ref "complete:word-rts-abi" ("--rts-abi" `isInfixOf` text)
    Just (code, _, err) -> check ref ("complete:word-exit (" ++ show code ++ "): " ++ take 200 err) False
    Nothing -> return ()
  outC <- runDriver ctx prog ["--complete-context", "--rts-abi", "--", ""]
  case outC of
    Just (ExitSuccess, text, _) -> do
      check ref "complete:ctx-bridge" ("bridge" `isInfixOf` text)
      check ref "complete:ctx-production" ("production" `isInfixOf` text)
    Just (code, _, err) -> check ref ("complete:ctx-exit (" ++ show code ++ "): " ++ take 200 err) False
    Nothing -> return ()
  outP <- runDriver ctx prog ["--complete-context", "--pure-th", "--", ""]
  case outP of
    Just (ExitSuccess, text, _) -> do
      check ref "complete:ctx-expand" ("expand" `isInfixOf` text)
      check ref "complete:ctx-check-hermetic" ("check-hermetic" `isInfixOf` text)
    Just (code, _, err) -> check ref ("complete:ctx-pureth-exit (" ++ show code ++ "): " ++ take 200 err) False
    Nothing -> return ()

-- | Minimal JSON integer lookup for the daemon status object: find
-- @"key":@ and read the number that follows. Independent of key order
-- and of string-value contents (the same approach as the unified
-- driver check's @extractJsonInt@).
extractJsonInt :: String -> String -> Maybe Int
extractJsonInt key out = go out
  where
    prefix = "\"" ++ key ++ "\":"
    go [] = Nothing
    go s@(_ : rest)
      | prefix `isPrefixOf` s = case reads (drop (length prefix) s) of
          [(n, _)] -> Just n
          _ -> Nothing
      | otherwise = go rest

-- | Daemon @--regen-codegen@ bypass leg: two identical compiles hit
-- the warm cache once; a regen compile bypasses without incrementing
-- hits while still completing.
daemonLegs :: Ctx -> FilePath -> IO ()
daemonLegs ctx prog = do
  let ref = cxRef ctx
      dir = cxWork ctx </> "daemon"
      sock = dir </> "ghcd.sock"
  createDirectoryIfMissing True dir
  -- The daemon server only binds inside a 0700 uid-owned directory
  -- ('UnifiedGhcdDaemon.ensureSocketDir'); a default-created temp dir
  -- is group/world-readable and would make the server refuse to start.
  -- 'setFileMode' (not 'setPermissions', which preserves group/other
  -- bits) establishes the exact mode.
  setFileMode dir 0o700
  writeFile (dir </> "K.hs") (kernelHsWith [] "7 * 6 + 1")
  let hitsOf label = do
        out <- runDriver ctx prog ["--daemon-status", "--socket", sock]
        case out of
          Just (ExitSuccess, text, _) -> case extractHits text of
            Just n -> return (Just n)
            Nothing -> do
              check ref ("daemon:status-parse:" ++ label ++ ": " ++ take 200 text) False
              return Nothing
          Just (code, _, err) -> do
            check ref ("daemon:status-exit:" ++ label ++ " (" ++ show code ++ "): " ++ take 200 err) False
            return Nothing
          Nothing -> return Nothing
      extractHits text = extractJsonInt "cache_hits" text
  first <- runDriver ctx prog ["--daemon", "--socket", sock, dir </> "K.hs", "-o", dir </> "a1.jar"]
  case first of
    Just (ExitSuccess, _, _) -> check ref "daemon:first-compile" True
    Just (code, _, err) -> check ref ("daemon:first-exit (" ++ show code ++ "): " ++ take 300 err) False
    Nothing -> return ()
  _ <- hitsOf "first"
  -- The warm-hit compile repeats the first request byte-for-byte
  -- (same @-o@): the daemon cache key covers the full normalized
  -- argv, so a different output path is a different request by design
  -- (a hit must not skip writing the requested file).
  second <- runDriver ctx prog ["--daemon", "--socket", sock, dir </> "K.hs", "-o", dir </> "a1.jar"]
  case second of
    Just (ExitSuccess, _, _) -> check ref "daemon:second-compile" True
    Just (code, _, err) -> check ref ("daemon:second-exit (" ++ show code ++ "): " ++ take 300 err) False
    Nothing -> return ()
  hits1 <- hitsOf "second"
  case hits1 of
    Just n -> check ref "daemon:warm-hit" (n >= 1)
    Nothing -> return ()
  third <- runDriver ctx prog ["--daemon", "--regen-codegen", "--socket", sock, dir </> "K.hs", "-o", dir </> "a3.jar"]
  case third of
    Just (ExitSuccess, _, _) -> check ref "daemon:regen-compile" True
    Just (code, _, err) -> check ref ("daemon:regen-exit (" ++ show code ++ "): " ++ take 300 err) False
    Nothing -> return ()
  hits2 <- hitsOf "regen"
  case (hits1, hits2) of
    (Just before, Just after) -> checkEq ref "daemon:regen-bypasses-cache" before after
    _ -> return ()
  stopped <- runDriver ctx prog ["--daemon-stop", "--socket", sock]
  case stopped of
    Just (ExitSuccess, _, _) -> check ref "daemon:stopped" True
    Just (code, _, err) -> check ref ("daemon:stop-exit (" ++ show code ++ "): " ++ take 200 err) False
    Nothing -> return ()

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

splitCsv :: String -> [String]
splitCsv [] = []
splitCsv text =
  let (field, rest) = break (== ',') text
  in trim field : case rest of
    [] -> []
    (_ : more) -> splitCsv more

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  args <- getArgs
  let require flag = case flagValue flag args of
        Just value -> return value
        Nothing -> do
          hPutStrLn stderr ("missing required flag " ++ flag ++ "\n" ++ checkUsage)
          exitFailure
  cli <- require "--cli"
  rtsClasses <- require "--rts-classes"
  nativeGhc <- require "--native-ghc"
  rtsOk <- doesDirectoryExist rtsClasses
  cliOk <- doesFileExist cli
  if not rtsOk
    then do
      hPutStrLn stderr ("--rts-classes is not a directory: " ++ rtsClasses)
      exitFailure
    else if not cliOk
      then do
        hPutStrLn stderr ("--cli binary does not exist: " ++ cli)
        exitFailure
      else do
        let java = maybe "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java" id (flagValue "--java" args)
            javap = maybe "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/javap" id (flagValue "--javap" args)
        tmpRoot <- case flagValue "--tmp" args of
          Just dir -> return dir
          Nothing -> do
            sysTmp <- getTemporaryDirectory
            return (sysTmp </> "wo-nofib-h-canonical")
        createDirectoryIfMissing True tmpRoot
        ref <- newTally
        let ctx = Ctx ref cli rtsClasses nativeGhc java javap tmpRoot
        libOut <- runBounded ref "libdir" 60 nativeGhc ["--print-libdir"]
        case libOut of
          Just (ExitSuccess, libdirText, _) | not (null (trim libdirText)) -> do
            let toolchain = InTreeToolchain (trim libdirText) "-O1"
            putStrLn "== canonical ghcjvm.rts.* checks =="
            pureLegs ctx
            let wanted = case flagValue "--programs" args of
                  Nothing -> kernels
                  Just csv -> filter (\(tag, _) -> tag `elem` splitCsv csv) kernels
            when (null wanted) (check ref "programs:known-tags" False)
            forM_ wanted $ \(tag, expr) -> do
              putStrLn ("-- kernel " ++ tag ++ " --")
              mProg <- compileKernel ctx toolchain tag expr
              case mProg of
                Nothing -> return ()
                Just (prog, jarPath) -> do
                  let hostDot = map dotForSlash (prodMainClass prog)
                      guestDot = map dotForSlash (dropHostSuffix (prodMainClass prog))
                  javapLeg ctx tag jarPath guestDot hostDot
                  liveLeg ctx tag expr jarPath hostDot
            putStrLn "-- unified driver --"
            prog <- stageBindist ctx
            linkLegs ctx prog
            refusalLegs ctx prog
            pureThLegs ctx prog
            helpLegs ctx prog
            reuseLegs ctx prog
            daemonLegs ctx prog
            Tally total failed <- readIORef ref
            putStrLn (show (total - failed) ++ "/" ++ show total ++ " assertions green")
            when (not (hasFlag "--keep-tmp" args)) (removeDirectoryRecursive tmpRoot)
            if failed == 0 then exitSuccess else exitFailure
          Just (code, _, err) -> do
            putStrLn ("FAIL libdir (" ++ show code ++ "): " ++ take 200 err)
            exitFailure
          Nothing -> exitFailure
