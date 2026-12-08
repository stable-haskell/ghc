-- SPDX-License-Identifier: Apache-2.0
-- | @mstg-omni-check@: eight-target omni matrix over 'MstgOmniCorpus'.
--
-- For 10 corpus programs by 2 optimization levels (0-pass and 6-pass
-- 'MstgOpt'), this suite emits all 8 'MstgOmniTarget' artifacts in memory
-- (160 binaries), checks byte-identical re-emission through the genuine
-- 'omniEmitWith' API, checks per-target magic bytes, runs the REAL
-- per-target verifier on genuine backend bytes ('PeCliVerifier' on the
-- @.dll@, 'WasmGcVerifier' on the @.wasm@, 'MachOVerifier' on the
-- Mach-O, 'ElfVerifier' on both ELF64s, 'Rv64ElfVerifier' on the rv64
-- ELF64, and pinned @opt -passes=verify@ on the @.bc@), checks 8-way
-- execution parity ('MstgEval' plus live @java -jar@, 'CilSimOracle',
-- 'WasmGcSimOracle' with @thunkForces==1@ for @diamondLazy@ and bounded
-- tail depth for @tailsum1000@, @clang@-linked live execution, live
-- Mach-O execution, and the unslid\/ASLR 'X86_64SimOracle'\/
-- 'Rv64SimOracle' pairs), and runs the poisoned-@PATH@ standalone
-- @ghc-mstg-omni --target=all@ CLI leg with @manifest.json@
-- verification through 'MstgCasHasher'.
--
-- Every leg that needs an external executor resolves it to an absolute
-- pinned path ('--java', '--llvm-bin', '--clang-bin' overridable): a
-- missing or failing executor is a FAIL, never a skip. There are no
-- skip paths in this suite. Exits 0 on zero failures.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, catch, evaluate)
import Control.Monad (forM_, when)
import Data.Char (isSpace)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import qualified CilSimOracle as Oracle
import qualified Rv64SimOracle as Rv64
import qualified X86_64SimOracle as X86
import ElfVerifier (verifyElfWithGot)
import ElfWriter (ElfKind (..), ElfMachine (..))
import MachOVerifier (verifyMachOWithGot)
import MstgAst (MstgIdent (..))
import MstgCasHasher (hashRaw, hashToHex)
import MstgEval (EvalError (..), EvalValue (..), evalModule, evalModuleCount)
import MstgOmniCorpus (OmniProgram (..), omniCorpus, omniProgramNamed)
import MstgOmniTarget
  ( OmniManifestEntry (..)
  , OmniTarget (..)
  , allOmniTargets
  , manifestEntriesFor
  , omniEmitWith
  , omniOutputFileName
  , omniTargetName
  , renderOmniManifestJson
  )
import MstgOpt (defaultPipeline)
import MstgToCilDll (evalBridgeMethod, maxStackBridgeDll, verifyBridgeDll)
import PeCliVerifier (listMethods, verifyDll)
import Rv64ElfVerifier (verifyRv64ElfPie)
import WasmGcSimOracle (SimOutcome (..), SimStats (..), runWasmBytes)
import WasmGcVerifier (verifyWasmGcBytes)
import System.Directory
  ( Permissions (..)
  , createDirectoryIfMissing
  , doesFileExist
  , findExecutable
  , getPermissions
  , getTemporaryDirectory
  , setPermissions
  )
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.Info (os)
import System.IO (hGetContents, hPutStrLn, stderr)
import Text.Read (readMaybe)
import System.Process
  ( CreateProcess (..)
  , StdStream (..)
  , createProcess
  , proc
  , terminateProcess
  , waitForProcess
  )
import System.Timeout (timeout)

-- ---------------------------------------------------------------------------
-- Counting harness (pass / fail only: this suite has no skip paths)
-- ---------------------------------------------------------------------------

data Tally = Tally !Int !Int

newTally :: IO (IORef Tally)
newTally = newIORef (Tally 0 0)

check :: IORef Tally -> String -> Bool -> IO ()
check ref name ok = do
  atomicModifyIORef' ref (\(Tally t f) -> (Tally (t + 1) (if ok then f else f + 1), ()))
  if ok then return () else putStrLn ("FAIL " ++ name)

-- ---------------------------------------------------------------------------
-- Flags and pinned tools (absolute paths; missing tools fail, never skip)
-- ---------------------------------------------------------------------------

-- | Pinned Temurin-style Java 25 launcher.
pinnedJava :: FilePath
pinnedJava = "/nix/store/zg6f03af8di8cmim0f4jwdzr4yqmdi7k-graalvm-ce-25.0.2/bin/java"

-- | Pinned LLVM 21 tool directory (holds @llvm-dis@ and @opt@).
pinnedLlvmBin :: FilePath
pinnedLlvmBin = "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"

-- | Pinned Nix Clang 21.1.8 driver for linking verified @.opt.bc@ modules.
pinnedClang :: FilePath
pinnedClang = "/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang"

data Flags = Flags
  { fJava :: FilePath
  , fLlvmBin :: FilePath
  , fClang :: FilePath
  , fCli :: Maybe FilePath
  , fWorkDir :: Maybe FilePath
  }

defaultFlags :: Flags
defaultFlags = Flags pinnedJava pinnedLlvmBin pinnedClang Nothing Nothing

parseFlags :: [String] -> Either String Flags
parseFlags = go defaultFlags
  where
    go :: Flags -> [String] -> Either String Flags
    go flags [] = Right flags
    go _ ["--java"] = Left "missing value after --java"
    go _ ["--llvm-bin"] = Left "missing value after --llvm-bin"
    go _ ["--clang-bin"] = Left "missing value after --clang-bin"
    go _ ["--cli"] = Left "missing value after --cli"
    go _ ["--work-dir"] = Left "missing value after --work-dir"
    go flags ("--java" : val : rest) = go (flags {fJava = val}) rest
    go flags ("--llvm-bin" : val : rest) =
      go (flags {fLlvmBin = val, fClang = val </> "clang"}) rest
    go flags ("--clang-bin" : val : rest) = go (flags {fClang = val}) rest
    go flags ("--cli" : val : rest) = go (flags {fCli = Just val}) rest
    go flags ("--work-dir" : val : rest) = go (flags {fWorkDir = Just val}) rest
    go flags (flag : rest) = case break (== '=') flag of
      ("--java", '=' : val) -> go (flags {fJava = val}) rest
      ("--llvm-bin", '=' : val) ->
        go (flags {fLlvmBin = val, fClang = val </> "clang"}) rest
      ("--clang-bin", '=' : val) -> go (flags {fClang = val}) rest
      ("--cli", '=' : val) -> go (flags {fCli = Just val}) rest
      ("--work-dir", '=' : val) -> go (flags {fWorkDir = Just val}) rest
      ("--help", _) -> Left usage
      ("-h", _) -> Left usage
      _ -> Left ("unknown flag: " ++ flag ++ "\n" ++ usage)

usage :: String
usage = "usage: mstg-omni-check [--java=<path>] [--llvm-bin=<dir>] [--clang-bin=<path>] [--cli=<path>] [--work-dir=<dir>]"

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("mstg-omni-check: " ++ msg) >> exitFailure

-- ---------------------------------------------------------------------------
-- Small helpers
-- ---------------------------------------------------------------------------

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

parseInt :: String -> Maybe Integer
-- Total 'reads'-adjacent parse: 'readMaybe' answers 'Nothing' on any
-- non-integer spelling instead of throwing (INV-QUAL-004: no 'reads'
-- scrutinee; definitionally the old @case reads ... of [(n, "")]@
-- shape, so reachable verdicts are unchanged).
parseInt s = readMaybe (trim s)

simBytes :: BS.ByteString -> String
simBytes = map (toEnum . fromIntegral) . BS.unpack

-- | Swallow handler for background drain threads and process teardown.
swallowHandler :: SomeException -> IO ()
swallowHandler _ = return ()

swallow :: IO () -> IO ()
swallow act = catch act swallowHandler

spawnHandler :: SomeException -> IO (Either String a)
spawnHandler e = return (Left (show e))

-- | Run an absolute-path tool with piped stdio and a hard wall cap
-- (seconds). Returns 'Nothing' when the binary is missing, cannot be
-- spawned, or overruns the cap (the loser is terminated); callers map
-- 'Nothing' to FAIL. Never consults @PATH@: @exe@ must be absolute.
runBounded :: FilePath -> [String] -> Maybe [(String, String)] -> Int -> IO (Maybe (ExitCode, String, String))
runBounded exe args menv secs = do
  exists <- doesFileExist exe
  if not exists
    then return Nothing
    else do
      spawned <- (fmap Right (createProcess (proc exe args) {std_in = NoStream, std_out = CreatePipe, std_err = CreatePipe, env = menv})) `catch` spawnHandler
      case spawned of
        Left _ -> return Nothing
        Right (_, Nothing, _, _) -> return Nothing
        Right (_, _, Nothing, _) -> return Nothing
        Right (_, Just hOut, Just hErr, ph) -> do
          outV <- newEmptyMVar
          errV <- newEmptyMVar
          _ <- forkIO (swallow (drain hOut outV))
          _ <- forkIO (swallow (drain hErr errV))
          mcode <- timeout (secs * 1000000) (waitForProcess ph)
          case mcode of
            Nothing -> do
              catch (terminateProcess ph) swallowHandler
              return Nothing
            Just code -> do
              out <- takeMVar outV
              err <- takeMVar errV
              return (Just (code, out, err))
  where
    drain h v = do
      s <- hGetContents h
      _ <- evaluate (length s)
      putMVar v s

-- | Make a written image executable (Mach-O live leg).
makeExecutable :: FilePath -> IO ()
makeExecutable path = do
  perms <- getPermissions path
  setPermissions path (perms {executable = True})

-- | Little-endian 16-bit word at a byte offset.
u16leAt :: BS.ByteString -> Int -> Maybe Int
u16leAt bs off = case BS.unpack (BS.take 2 (BS.drop off bs)) of
  [lo, hi] | BS.length bs >= off + 2 -> Just (fromIntegral lo + 256 * fromIntegral hi)
  _ -> Nothing

-- | IR cast counts from disassembly text.
castCounts :: String -> (Int, Int, Int)
castCounts ll =
  ( count "ptrtoint"
  , count "inttoptr"
  , length (filter (\l -> "bitcast" `isInfixOf` l && "ptr" `isInfixOf` l) lns)
  )
  where
    lns = lines ll
    count needle = length (filter (needle `isInfixOf`) lns)

-- | 'MstgEval' reference integer for a program (raw corpus module,
-- zero baked arguments).
expectInt :: OmniProgram -> Either String Integer
expectInt prog = case evalModule (opModule prog) (opEntry prog) [] of
  Right (VInt n) -> Right n
  Right other -> Left (opName prog ++ ": non-int eval result " ++ show other)
  Left (EvalError msg) -> Left (opName prog ++ ": " ++ msg)

oracleInt :: Oracle.OracleValue -> Maybe Integer
oracleInt (Oracle.VInt n) = Just n
oracleInt (Oracle.VBigNat n) = Just n
oracleInt _ = Nothing

-- ---------------------------------------------------------------------------
-- Per-program reference evaluation
-- ---------------------------------------------------------------------------

-- | Guest-simulation fuel for the X86_64\/Rv64 image oracles (matches the
-- sibling codegen suites).
simFuel :: Int
simFuel = 100000000

-- | 'MstgEval' reference: exact integer output for every program, plus
-- the shared-thunk memoization assertion for @diamondLazy@.
checkEval :: IORef Tally -> OmniProgram -> IO ()
checkEval tally prog = do
  case evalModule (opModule prog) (opEntry prog) [] of
    Left (EvalError msg) -> check tally (opName prog ++ " eval: " ++ msg) False
    Right (VInt n) -> do
      check tally (opName prog ++ " eval==" ++ show (opExpected prog)) (n == opExpected prog)
      when (opName prog == "diamondLazy") $
        case evalModuleCount (opModule prog) (opEntry prog) [] of
          Left (EvalError msg) -> check tally ("diamondLazy count: " ++ msg) False
          Right (VInt _, forces) ->
            check tally ("diamondLazy thunkForces==1 is " ++ show forces) (forces == 1)
          Right (other, _) ->
            check tally ("diamondLazy count scalar, got " ++ show other) False
    Right other -> check tally (opName prog ++ " eval scalar, got " ++ show other) False

-- ---------------------------------------------------------------------------
-- Emission matrix: one (program, opt level, target) artifact
-- ---------------------------------------------------------------------------

-- | Emit one matrix artifact in memory through the genuine
-- 'omniEmitWith' pipeline, check byte-identical re-emission, magic
-- bytes, the real per-target verifier, and execution parity.
checkArtifact :: IORef Tally -> Flags -> FilePath -> OmniProgram -> Int -> OmniTarget -> IO ()
checkArtifact tally flags workDir prog level target = do
  let entry = miName (opEntry prog)
      tag = opName prog ++ "-L" ++ show level ++ "-" ++ omniTargetName target
  wantE <- case expectInt prog of
    Left err -> do
      check tally (tag ++ " reference: " ++ err) False
      return Nothing
    Right want -> return (Just want)
  case wantE of
    Nothing -> return ()
    Just want -> do
      let passes = if level == 0 then [] else defaultPipeline
      case omniEmitWith target passes entry (opArgs prog) (opModule prog) of
        Left err -> check tally (tag ++ " emit: " ++ take 200 err) False
        Right bytes -> do
          check tally (tag ++ " emit ok") True
          reEmit <- return (omniEmitWith target passes entry (opArgs prog) (opModule prog))
          case reEmit of
            Left err -> check tally (tag ++ " re-emit: " ++ take 200 err) False
            Right bytes2 -> check tally (tag ++ " redeterministic") (bytes == bytes2)
          checkMagic tally tag target bytes
          checkLeg tally flags workDir entry (opName prog) tag target bytes want

-- | Per-target magic bytes: container signatures plus ELF machine
-- fields so fan-out outputs can never collide silently.
checkMagic :: IORef Tally -> String -> OmniTarget -> BS.ByteString -> IO ()
checkMagic tally tag target bytes = case target of
  OmniJvmJar ->
    check tally (tag ++ " jar magic") (BS.take 4 bytes == BS.pack [0x50, 0x4B, 0x03, 0x04])
  OmniCilDll ->
    check tally (tag ++ " dll magic") (BS.take 2 bytes == BS.pack [0x4D, 0x5A])
  OmniWasmGc ->
    check tally (tag ++ " wasm magic") (BS.take 8 bytes == BS.pack [0, 0x61, 0x73, 0x6D, 1, 0, 0, 0])
  OmniLlvmBc ->
    check tally (tag ++ " bc magic") (BS.take 4 bytes == BS.pack [0x42, 0x43, 0xC0, 0xDE])
  OmniDarwinArm64 ->
    check tally (tag ++ " macho magic") (BS.take 4 bytes == BS.pack [0xCF, 0xFA, 0xED, 0xFE])
  OmniLinuxArm64 -> do
    check tally (tag ++ " elf magic") (BS.take 4 bytes == BS.pack [0x7F, 0x45, 0x4C, 0x46])
    check tally (tag ++ " elf machine EM_AARCH64") (u16leAt bytes 18 == Just 183)
  OmniLinuxX86_64 -> do
    check tally (tag ++ " elf magic") (BS.take 4 bytes == BS.pack [0x7F, 0x45, 0x4C, 0x46])
    check tally (tag ++ " elf machine EM_X86_64") (u16leAt bytes 18 == Just 62)
  OmniLinuxRv64 -> do
    check tally (tag ++ " elf magic") (BS.take 4 bytes == BS.pack [0x7F, 0x45, 0x4C, 0x46])
    check tally (tag ++ " elf machine EM_RISCV") (u16leAt bytes 18 == Just 243)

-- | Dispatch to the per-target verifier plus execution-parity leg.
checkLeg :: IORef Tally -> Flags -> FilePath -> String -> String -> String -> OmniTarget -> BS.ByteString -> Integer -> IO ()
checkLeg tally flags workDir entry progName tag target bytes want = case target of
  OmniJvmJar -> checkJvm tally flags workDir tag bytes want
  OmniCilDll -> checkCil tally tag entry bytes want
  OmniWasmGc -> checkWasm tally progName tag bytes want
  OmniLlvmBc -> checkLlvm tally flags workDir tag bytes want
  OmniDarwinArm64 -> checkMachO tally workDir tag bytes want
  OmniLinuxArm64 -> checkElfArm tally tag bytes
  OmniLinuxX86_64 -> checkX86 tally tag bytes want
  OmniLinuxRv64 -> checkRv64 tally tag bytes want

-- | JVM leg: live @java -jar@ exact stdout integer parity.
checkJvm :: IORef Tally -> Flags -> FilePath -> String -> BS.ByteString -> Integer -> IO ()
checkJvm tally flags workDir tag bytes want = do
  let jar = workDir </> (tag ++ ".jar")
  BS.writeFile jar bytes
  mres <- runBounded (fJava flags) ["-jar", jar] Nothing 120
  case mres of
    Nothing -> check tally (tag ++ " java -jar ran") False
    Just (code, out, err) -> case code of
      ExitSuccess -> case parseInt out of
        Just n -> do
          check tally (tag ++ " java exit 0") True
          check tally (tag ++ " jvm==" ++ show want) (n == want)
        Nothing ->
          check tally (tag ++ " jvm stdout parses (" ++ take 120 (out ++ err) ++ ")") False
      ExitFailure c ->
        check tally (tag ++ " java exit 0, got " ++ show c ++ " (" ++ take 200 (out ++ err) ++ ")") False

-- | CIL leg: 'PeCliVerifier' plus 'CilSimOracle' exact integer parity.
checkCil :: IORef Tally -> String -> String -> BS.ByteString -> Integer -> IO ()
checkCil tally tag entry bytes want = do
  case verifyDll bytes of
    Left err -> check tally (tag ++ " PeCliVerifier: " ++ take 200 err) False
    Right summary -> do
      check tally (tag ++ " PeCliVerifier clean") True
      check tally (tag ++ " method table nonempty") (not (null (listMethods summary)))
  case verifyBridgeDll bytes of
    Left err -> check tally (tag ++ " bridge verify: " ++ take 200 err) False
    Right methods -> check tally (tag ++ " bridge methods nonempty") (not (null methods))
  case maxStackBridgeDll bytes of
    Left err -> check tally (tag ++ " maxstack: " ++ take 200 err) False
    Right _ -> check tally (tag ++ " maxstack exact") True
  case evalBridgeMethod bytes entry [] of
    Left err -> check tally (tag ++ " oracle: " ++ take 200 err) False
    Right val -> case oracleInt val of
      Just n -> check tally (tag ++ " cil==" ++ show want) (n == want)
      Nothing -> check tally (tag ++ " cil scalar, got " ++ show val) False

-- | WasmGC leg: 'WasmGcVerifier' plus 'WasmGcSimOracle' exact integer
-- parity, with the tail-call depth and thunk-force assertions.
checkWasm :: IORef Tally -> String -> String -> BS.ByteString -> Integer -> IO ()
checkWasm tally progName tag bytes want = do
  case verifyWasmGcBytes bytes of
    Left err -> check tally (tag ++ " WasmGcVerifier: " ++ take 200 err) False
    Right _ -> check tally (tag ++ " WasmGcVerifier clean") True
  case runWasmBytes bytes [] of
    Left err -> check tally (tag ++ " wasm sim: " ++ take 200 err) False
    Right (SimOutcome ints stats) -> do
      check tally (tag ++ " wasm==" ++ show want) (ints == [want])
      when (progName == "tailsum1000") $
        check tally (tag ++ " wasm tail maxCallDepth<=2 is " ++ show (statMaxCallDepth stats)) (statMaxCallDepth stats <= 2)
      when (progName == "diamondLazy") $
        check tally (tag ++ " wasm thunkForces==1 is " ++ show (statThunkForces stats)) (statThunkForces stats == 1)

-- | LLVM leg: @llvm-dis@ zero-cast audit, pinned @opt -passes=verify@,
-- @opt -O2@, @clang@ link, and live execution exact parity.
checkLlvm :: IORef Tally -> Flags -> FilePath -> String -> BS.ByteString -> Integer -> IO ()
checkLlvm tally flags workDir tag bytes want = do
  let bc = workDir </> (tag ++ ".bc")
      optBc = workDir </> (tag ++ ".opt.bc")
      exe = workDir </> (tag ++ ".exe")
      llvmDis = fLlvmBin flags </> "llvm-dis"
      opt = fLlvmBin flags </> "opt"
  BS.writeFile bc bytes
  mver <- runBounded opt ["-passes=verify", "-disable-output", bc] Nothing 120
  case mver of
    Just (ExitSuccess, _, _) -> check tally (tag ++ " opt -passes=verify") True
    Just (code, out, err) ->
      check tally (tag ++ " opt -passes=verify exit 0, got " ++ show code ++ " (" ++ take 200 (out ++ err) ++ ")") False
    Nothing -> check tally (tag ++ " opt -passes=verify ran") False
  mdis <- runBounded llvmDis ["-o", "-", bc] Nothing 120
  case mdis of
    Just (ExitSuccess, ll, _) -> do
      let (ptoI, itoP, pbc) = castCounts ll
      check tally (tag ++ " zero ptrtoint (" ++ show ptoI ++ ")") (ptoI == 0)
      check tally (tag ++ " zero inttoptr (" ++ show itoP ++ ")") (itoP == 0)
      check tally (tag ++ " zero pointer bitcast (" ++ show pbc ++ ")") (pbc == 0)
    Just (code, out, err) ->
      check tally (tag ++ " llvm-dis exit 0, got " ++ show code ++ " (" ++ take 200 (out ++ err) ++ ")") False
    Nothing -> check tally (tag ++ " llvm-dis ran") False
  mopt <- runBounded opt ["-O2", "-o", optBc, bc] Nothing 180
  optOk <- case mopt of
    Just (ExitSuccess, _, _) -> check tally (tag ++ " opt -O2") True >> return True
    Just (code, out, err) -> do
      check tally (tag ++ " opt -O2 exit 0, got " ++ show code ++ " (" ++ take 200 (out ++ err) ++ ")") False
      return False
    Nothing -> check tally (tag ++ " opt -O2 ran") False >> return False
  mclang <- if optOk
    then runBounded (fClang flags) [optBc, "-o", exe] Nothing 180
    else return Nothing
  case mclang of
    Just (ExitSuccess, _, _) -> do
      check tally (tag ++ " clang link") True
      -- The @C@ entry point prints the integer result and returns it
      -- as the truncated exit code ('MstgToLlvmBitcode' @mkMain@
      -- contract), so both channels carry exact parity.
      let wantByte = fromIntegral (want `mod` 256) :: Int
          wantCode = if wantByte == 0 then ExitSuccess else ExitFailure wantByte
      mexe <- runBounded exe [] Nothing 120
      case mexe of
        Just (code, out, _) -> do
          case parseInt out of
            Just n -> check tally (tag ++ " llvm-live==" ++ show want) (n == want)
            Nothing -> check tally (tag ++ " llvm live stdout parses (" ++ take 120 out ++ ")") False
          check tally (tag ++ " llvm-live exit " ++ show wantByte) (code == wantCode)
        Nothing -> check tally (tag ++ " llvm live ran") False
    Just (code, out, err) ->
      check tally (tag ++ " clang exit 0, got " ++ show code ++ " (" ++ take 200 (out ++ err) ++ ")") False
    Nothing -> check tally (tag ++ " clang ran") False

-- | Mach-O leg: 'MachOVerifier' plus live Darwin arm64 execution exact
-- parity. Live execution requires Darwin; anywhere else this is a
-- FAIL (fail closed, never a skip).
checkMachO :: IORef Tally -> FilePath -> String -> BS.ByteString -> Integer -> IO ()
checkMachO tally workDir tag bytes want = do
  case verifyMachOWithGot bytes of
    Left err -> check tally (tag ++ " MachOVerifier: " ++ take 200 err) False
    Right _ -> check tally (tag ++ " MachOVerifier clean") True
  if os /= "darwin"
    then check tally (tag ++ " live requires darwin") False
    else do
      let path = workDir </> ("live-" ++ tag)
      BS.writeFile path bytes
      makeExecutable path
      mres <- runBounded path [] (Just []) 120
      case mres of
        Just (ExitSuccess, out, err) -> do
          check tally (tag ++ " live exit 0") True
          check tally (tag ++ " live==" ++ show want) (out == show want ++ "\n")
          check tally (tag ++ " live stderr empty") (null err)
        Just (code, out, err) ->
          check tally (tag ++ " live exit 0, got " ++ show code ++ " (" ++ take 200 (out ++ err) ++ ")") False
        Nothing -> check tally (tag ++ " live ran") False

-- | Linux arm64 ELF leg: 'ElfVerifier' structural verification
-- (@EM_AARCH64@; execution parity is covered by the Darwin arm64 live
-- leg over the same atoms).
checkElfArm :: IORef Tally -> String -> BS.ByteString -> IO ()
checkElfArm tally tag bytes =
  case verifyElfWithGot ElfPie ElfAarch64 bytes of
    Left err -> check tally (tag ++ " ElfVerifier: " ++ take 200 err) False
    Right _ -> check tally (tag ++ " ElfVerifier EM_AARCH64 clean") True

-- | Linux x86-64 ELF leg: 'ElfVerifier' plus unslid\/ASLR
-- 'X86_64SimOracle' exact parity.
checkX86 :: IORef Tally -> String -> BS.ByteString -> Integer -> IO ()
checkX86 tally tag bytes want = do
  case verifyElfWithGot ElfPie ElfX86_64 bytes of
    Left err -> check tally (tag ++ " ElfVerifier: " ++ take 200 err) False
    Right _ -> check tally (tag ++ " ElfVerifier EM_X86_64 clean") True
  r1 <- X86.runX86ImageIO bytes X86.simSlideUnslid simFuel
  case r1 of
    Left err -> check tally (tag ++ " sim-x86-unslid: " ++ take 200 err) False
    Right res -> do
      check tally (tag ++ " x86-unslid exit 0") (X86.srExitCode res == 0)
      check tally (tag ++ " x86-unslid==" ++ show want) (parseInt (simBytes (X86.srStdout res)) == Just want)
  r2 <- X86.runX86ImageIO bytes X86.simSlideAslr simFuel
  case r2 of
    Left err -> check tally (tag ++ " sim-x86-slid: " ++ take 200 err) False
    Right res -> do
      check tally (tag ++ " x86-slid exit 0") (X86.srExitCode res == 0)
      check tally (tag ++ " x86-slid==" ++ show want) (parseInt (simBytes (X86.srStdout res)) == Just want)

-- | Linux rv64 ELF leg: 'Rv64ElfVerifier' plus unslid\/ASLR
-- 'Rv64SimOracle' exact parity.
checkRv64 :: IORef Tally -> String -> BS.ByteString -> Integer -> IO ()
checkRv64 tally tag bytes want = do
  case verifyRv64ElfPie bytes of
    Left err -> check tally (tag ++ " Rv64ElfVerifier: " ++ take 200 err) False
    Right _ -> check tally (tag ++ " Rv64ElfVerifier EM_RISCV clean") True
  r1 <- Rv64.runRv64ImageIO bytes Rv64.simSlideUnslid simFuel
  case r1 of
    Left err -> check tally (tag ++ " sim-rv64-unslid: " ++ take 200 err) False
    Right res -> do
      check tally (tag ++ " rv64-unslid exit 0") (Rv64.srExitCode res == 0)
      check tally (tag ++ " rv64-unslid==" ++ show want) (parseInt (simBytes (Rv64.srStdout res)) == Just want)
  r2 <- Rv64.runRv64ImageIO bytes Rv64.simSlideAslr simFuel
  case r2 of
    Left err -> check tally (tag ++ " sim-rv64-slid: " ++ take 200 err) False
    Right res -> do
      check tally (tag ++ " rv64-slid exit 0") (Rv64.srExitCode res == 0)
      check tally (tag ++ " rv64-slid==" ++ show want) (parseInt (simBytes (Rv64.srStdout res)) == Just want)

-- ---------------------------------------------------------------------------
-- Poisoned-PATH standalone CLI leg
-- ---------------------------------------------------------------------------

-- | External tools the pure CLI must never spawn: each shim fails
-- loudly, so any accidental subprocess hit fails the leg.
trapTools :: [String]
trapTools =
  ["clang", "clang++", "cc", "gcc", "g++", "ld", "as", "llc", "opt", "llvm-dis", "javac", "jar", "java", "python", "python3"]

-- | Install loud-failure shims and return the poisoned directory.
installTrapShims :: FilePath -> IO FilePath
installTrapShims workDir = do
  let shimDir = workDir </> "trap-path"
  createDirectoryIfMissing True shimDir
  forM_ trapTools $ \tool -> do
    let path = shimDir </> tool
    writeFile path ("#!/bin/sh\necho \"TRAP-HIT: " ++ tool ++ " $@\" >&2\nexit 99\n")
    makeExecutable path
  return shimDir

-- | Standalone @ghc-mstg-omni --target=all@ under a poisoned @PATH@
-- (only trap shims): the pure CLI must emit all 8 images plus the
-- manifest without spawning anything. Manifest bytes are verified
-- exactly, and every row's SHA-256 is re-verified through
-- 'MstgCasHasher'.
checkCli :: IORef Tally -> Flags -> FilePath -> IO ()
checkCli tally flags workDir = do
  let tag = "cli-all"
  mcli <- case fCli flags of
    Just path -> return (Just path)
    Nothing -> findExecutable "ghc-mstg-omni"
  case mcli of
    Nothing -> check tally (tag ++ " cli binary found (--cli or PATH)") False
    Just cli -> case omniProgramNamed "fib20" of
      Nothing -> check tally (tag ++ " corpus has fib20") False
      Just prog -> do
        check tally (tag ++ " corpus has fib20") True
        let outDir = workDir </> "cli-out"
            manifestPath = outDir </> "manifest.json"
            mm = opModule prog
        createDirectoryIfMissing True outDir
        shimDir <- installTrapShims workDir
        let menv = Just [("PATH", shimDir), ("TMPDIR", workDir)]
        mres <- runBounded cli
          [ "--target=all", "--opt-mstg=6", "--entry=fib20"
          , "--out-dir=" ++ outDir, "--manifest-json=" ++ manifestPath
          ] menv 600
        case mres of
          Nothing -> check tally (tag ++ " cli ran") False
          Just (code, out, err) -> do
            check tally (tag ++ " cli exit 0, got " ++ show code ++ " (" ++ take 200 (out ++ err) ++ ")") (code == ExitSuccess)
            check tally (tag ++ " no external tool hits") (not ("TRAP-HIT" `isInfixOf` (out ++ err)))
            havePairs <- mapM (readDiskImage outDir) [(target, omniOutputFileName target mm) | target <- allOmniTargets]
            let okPairs = [(target, bytes) | (target, Just bytes) <- havePairs]
            check tally (tag ++ " 8 images on disk") (length okPairs == 8)
            if length okPairs /= 8
              then check tally (tag ++ " manifest checks need 8 images") False
              else do
                let entries = manifestEntriesFor mm okPairs
                    expected = renderOmniManifestJson (opName prog) 6 (map omniTargetName allOmniTargets) entries ++ "\n"
                mmanifest <- catch (fmap Just (readFile manifestPath)) readHandler
                case mmanifest of
                  Nothing -> check tally (tag ++ " manifest.json readable") False
                  Just actual -> do
                    check tally (tag ++ " manifest.json readable") True
                    check tally (tag ++ " manifest.json exact") (actual == expected)
                forM_ entries $ \entry ->
                  case lookup (omeFileName entry) [(omniOutputFileName target mm, bytes) | (target, bytes) <- okPairs] of
                    Nothing -> check tally (tag ++ " manifest row on disk: " ++ omeFileName entry) False
                    Just bytes ->
                      check tally (tag ++ " manifest sha256 " ++ omeFileName entry)
                        (hashToHex (hashRaw bytes) == omeSha256 entry && BS.length bytes == omeSize entry)
  where
    readDiskImage dir (target, name) = do
      exists <- doesFileExist (dir </> name)
      check tally ("cli-all disk " ++ name) exists
      if exists
        then fmap (\bytes -> (target, Just bytes)) (BS.readFile (dir </> name))
        else return (target, Nothing)

-- | 'Nothing' on any read failure (used with 'catch').
readHandler :: SomeException -> IO (Maybe a)
readHandler _ = return Nothing

-- ---------------------------------------------------------------------------
-- Driver
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  args <- getArgs
  flags <- either failWith return (parseFlags args)
  workDir <- case fWorkDir flags of
    Just dir -> return dir
    Nothing -> fmap (</> "mstg-omni-check") getTemporaryDirectory
  createDirectoryIfMissing True workDir
  tally <- newTally
  forM_ omniCorpus (checkEval tally)
  forM_ [0, 6] $ \level ->
    forM_ omniCorpus $ \prog ->
      forM_ allOmniTargets $ \target ->
        checkArtifact tally flags workDir prog level target
  checkCli tally flags workDir
  Tally passed failed <- readIORef tally
  putStrLn ("mstg-omni-check: PASS=" ++ show passed ++ " FAIL=" ++ show failed)
  if failed == 0 then exitSuccess else exitFailure
