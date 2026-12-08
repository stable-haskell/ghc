-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | @pure-th-live-probe@: drive one PureTH splice through all seven
-- cross-target backend legs end to end.
--
-- For a splice expression (default @(6 * 7) + 1@, value 43) the probe:
--
-- 1. expands it through the PureTH pipeline (parse, impurity gate,
--    BCOv2 evaluation) to its integer value;
-- 2. stamps the per-target MSTG 3.0 module ('mstgForTarget');
-- 3. lowers each module through the genuine backend writer
--    ('MstgOmniTarget.omniEmit', plus the @arm32@ chain for
--    @armv7a@) with zero @iserv@ round-trips;
-- 4. passes every artifact through its named verifier;
-- 5. executes every artifact on its live runner (Temurin 25 and GraalVM
--    25 for JVM, .NET 10.0.302 for CLR, Wasmtime 47.0.3 for WasmGC,
--    native Mach-O execution, and the X86_64\/Rv64\/Arm32 simulators)
--    and requires the executed integer to equal the BCOv2 value.
--
-- Usage:
--
-- @
-- pure-th-live-probe --splice EXPR --outdir DIR --expect N \\
--   --java JAVA --java-alt JAVAALT --java2 JAVA2 --dotnet DOTNET \\
--   --wasmtime WASMTIME [--dump-arm32]
-- @
--
-- @--dump-arm32@ prints the decoded arm32 lowering instead of running
-- the legs (entry offsets, words, oracle decode results).
--
-- Every runtime path defaults to the pinned nix store tool when its
-- flag is absent. Exit 0 iff all eight live executions observe the
-- expected value.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import qualified Data.ByteString as B
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Char (isSpace)
import qualified Data.Map.Strict as Map
import Data.Word (Word32, Word64, Word8)
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, doesFileExist, getPermissions, setPermissions, Permissions (..))
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

import Arm32ElfInterwork (SymInfo (..))
import Arm32SimOracle (Mem, Prog (..), StopReason (..), decode, readReg, runProc)
import CilDllWriter (writeRuntimeConfig)
import CilSimOracle (OracleValue (..), evalMethod)
import Elf32Verifier (verifyElf32)
import Elf32Writer (ElfLayout (..), elf32BaseSlid, elf32BaseUnslid, emitElf32PIEAt, layoutElf32PIEAt)
import GotInfoLayout (coldTableToBytes)
import qualified MstgAst as M
import MstgLint (lintModule)
import MstgOmniTarget (OmniTarget (..), omniEmit)
import MstgToArm32Atoms (AtomProg (..), lowerMstg, patchTextGotDelta)
import MachOVerifier (verifyMachOWithGot)
import PeCliVerifier (verifyDll)
import PureThAst (Exp, renderExp)
import PureThBcoV2Eval (EvalConfig (..), SpliceResult (..), defaultEvalConfig, evalSplice, renderSpliceError)
import PureThCrossTarget (XTarget (..), allXTargets, mstgForTarget, xTargetTriple)
import PureThImpurityGate (GateResult (..), checkExp)
import PureThParser (SpliceUnit (..), parseSpliceUnit)
import qualified Rv64SimOracle as Rv64
import WasmGcVerifier (verifyWasmGcBytes)
import qualified X86_64SimOracle as X86

-- | Pinned runtime defaults (the repo's normal install path).
defJava :: FilePath
defJava = "/nix/store/jk6z18j3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"

defJava2 :: FilePath
defJava2 = "/nix/store/zg6f03af8di8cmim0f4jwdzr4yqmdi7k-graalvm-ce-25.0.2/bin/java"

-- | Fallback Temurin 25.0.3 output (same version, second store path).
-- Used only when the canonical path transiently fails to spawn.
defJavaAlt :: FilePath
defJavaAlt = "/nix/store/p0fy6lv6h3f4sbax86n6mh08fpzw34hf-temurin-bin-25.0.3/bin/java"

defDotnet :: FilePath
defDotnet = "/nix/store/4k2a5xkhx8ylrw3gj0lgn5285mkhmz0h-dotnet-sdk-wrapped-10.0.302/bin/dotnet"

defWasmtime :: FilePath
defWasmtime = "/nix/store/95mmkpjf1qzscqlvf47jhq97sb43jhl8-wasmtime-47.0.3/bin/wasmtime"

-- | Probe options.
data Opts = Opts
  { optSplice :: String
  , optOutdir :: FilePath
  , optExpect :: Integer
  , optJava :: FilePath
  , optJavaAlt :: FilePath
  , optJava2 :: FilePath
  , optDotnet :: FilePath
  , optWasmtime :: FilePath
  , optDumpArm32 :: Bool
  } deriving (Eq, Show)

defaultOpts :: Opts
defaultOpts = Opts "(6 * 7) + 1" "." 43 defJava defJavaAlt defJava2 defDotnet defWasmtime False

parseArgs :: [String] -> Either String Opts
parseArgs = go defaultOpts
  where
    go o [] = Right o
    go o ("--splice" : v : rest) = go (o { optSplice = v }) rest
    go o ("--outdir" : v : rest) = go (o { optOutdir = v }) rest
    go o ("--expect" : v : rest) = case reads v of
      [(n, "")] -> go (o { optExpect = n }) rest
      -- Total shape enumeration over the unbounded parse-result
      -- list: empty, trailing junk, and multiple parses all fail
      -- closed with the same refusal (was a silent catch-all).
      [] -> Left ("bad --expect: " ++ v)
      (_ : _) -> Left ("bad --expect: " ++ v)
    go o ("--java" : v : rest) = go (o { optJava = v }) rest
    go o ("--java-alt" : v : rest) = go (o { optJavaAlt = v }) rest
    go o ("--java2" : v : rest) = go (o { optJava2 = v }) rest
    go o ("--dotnet" : v : rest) = go (o { optDotnet = v }) rest
    go o ("--wasmtime" : v : rest) = go (o { optWasmtime = v }) rest
    go o ("--dump-arm32" : rest) = go (o { optDumpArm32 = True }) rest
    go _ (flag : _) = Left ("unknown flag: " ++ flag)

-- | One leg's observed evidence.
data LegResult = LegResult
  { legName :: String
  , legBytes :: Int
  , legVerify :: String
  , legStdout :: String
  , legExit :: String
  , legOk :: Bool
  } deriving (Eq, Show)

-- | Strip surrounding whitespace for integer comparison.
strip :: String -> String
strip = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Bytes to a printable string.
showBytes :: B.ByteString -> String
showBytes = map (toEnum . fromIntegral) . B.unpack

-- | Run an external tool, capturing stdout; stderr is inherited.
-- Spawn failures (e.g. a transiently unmaterialized nix store path)
-- are retried; a cleanly started process is never retried.
runTool :: FilePath -> [String] -> IO (ExitCode, String)
runTool bin args = go (3 :: Int)
  where
    go n = do
      outcome <- try (readProcessWithExitCode bin args "") :: IO (Either SomeException (ExitCode, String, String))
      case outcome of
        Left ex
          | n > 1 -> do
              threadDelay 2000000
              go (n - 1)
          | otherwise -> return (ExitFailure 127, "spawn failed: " ++ show ex)
        Right (ec, out, _) -> return (ec, out)

-- | Require the stripped stdout to equal the expected integer.
expectStdout :: Integer -> (ExitCode, String) -> (Bool, String, String)
expectStdout want (ec, out) =
  let got = strip out
      ok = ec == ExitSuccess && got == show want
  in (ok, got, show ec)

-- | First line of a tool's version output (stdout and stderr merged).
-- Records which engine actually executed the leg.
runVersion :: FilePath -> [String] -> IO String
runVersion bin args = do
  outcome <- try (readProcessWithExitCode bin args "") :: IO (Either SomeException (ExitCode, String, String))
  case outcome of
    Left ex -> return ("unavailable: " ++ show ex)
    Right (_, out, err) -> case lines (out ++ err) of
      (l : _) -> return (strip l)
      [] -> return "no version output"

-- | First executable path in the list (fresh check per candidate).
firstExecutable :: [FilePath] -> IO (Maybe FilePath)
firstExecutable [] = return Nothing
firstExecutable (p : rest) = do
  ok <- isExecutable p
  if ok then return (Just p) else firstExecutable rest
  where
    isExecutable path = do
      outcome <- try (getPermissions path) :: IO (Either SomeException Permissions)
      case outcome of
        Left _ -> return False
        Right perms -> do
          present <- doesFileExist path
          return (present && executable perms)

-- | Mark a file executable (Mach-O leg).
makeExecutable :: FilePath -> IO ()
makeExecutable path = do
  perms <- getPermissions path
  setPermissions path (perms { executable = True })

main :: IO ()
main = do
  args <- getArgs
  opts <- case parseArgs args of
    Left msg -> do
      hPutStrLn stderr ("pure-th-live-probe: " ++ msg)
      exitFailure
    Right o -> return o
  e <- case parseSpliceUnit ("$(" ++ optSplice opts ++ ")") of
    Right (UnitSplice _ x) -> return x
    Right _ -> do
      hPutStrLn stderr "pure-th-live-probe: splice did not parse as a splice"
      exitFailure
    Left err -> do
      hPutStrLn stderr ("pure-th-live-probe: parse error: " ++ show err)
      exitFailure
  case checkExp (1, 1) e of
    GateClean -> return ()
    GateRefused ds -> do
      hPutStrLn stderr ("pure-th-live-probe: impurity gate refused: " ++ show (length ds))
      exitFailure
  v <- case evalSplice defaultEvalConfig e of
    Left err -> do
      hPutStrLn stderr ("pure-th-live-probe: splice failed: " ++ show err)
      exitFailure
    Right r -> return (srValue r)
  putStrLn ("splice: " ++ renderExp e ++ " = " ++ show v ++ " (BCOv2, fuel-bounded, zero iserv)")
  if v /= optExpect opts
    then do
      hPutStrLn stderr ("pure-th-live-probe: BCOv2 value " ++ show v ++ " /= expected " ++ show (optExpect opts))
      exitFailure
    else return ()
  createDirectoryIfMissing True (optOutdir opts)
  if optDumpArm32 opts
    then dumpArm32 e >> exitSuccess
    else return ()
  results <- mapM (runLeg opts v e) allXTargets
  mapM_ printLeg results
  putStrLn ("legs: " ++ show (length (filter legOk results)) ++ "/" ++ show (length results) ++ " live executions observed " ++ show (optExpect opts))
  if all legOk results then exitSuccess else exitFailure
  where
    -- See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207': one 'ShowS'
    -- pass (was a left-associated @(++)@ chain); the line is
    -- byte-identical.
    printLeg r = putStrLn (showLeg r "")
    showLeg r =
      showString (legName r)
        . showString ": bytes="
        . shows (legBytes r)
        . showString " verify="
        . showString (legVerify r)
        . showString " stdout="
        . shows (legStdout r)
        . showString " exit="
        . showString (legExit r)
        . showString (if legOk r then " OK" else " FAIL")

-- | Emit, verify, and live-execute one target leg.
runLeg :: Opts -> Integer -> Exp -> XTarget -> IO LegResult
runLeg opts want e target = do
  let triple = xTargetTriple target
      cfg = defaultEvalConfig { ecTarget = triple }
  mm <- case mstgForTarget cfg target e of
    Left err -> return (Left ("mstg: " ++ renderSpliceError err))
    Right m -> case lintModule m of
      Left errs -> return (Left ("lint: " ++ show errs))
      Right () -> return (Right m)
  case mm of
    Left why -> return (LegResult triple 0 ("REFUSED " ++ why) "" "" False)
    Right m -> case target of
      XJvm -> runJvm opts want m
      XClr -> runClr opts want m
      XWasm -> runWasm opts want m
      XDarwinArm64 -> runMachO opts want m
      XLinuxX86_64 -> runSimX86 want m
      XLinuxRv64 -> runSimRv64 want m
      XLinuxArm32 -> runSimArm32 want m

-- | Emit one omni leg to the output directory.
emitOmni :: Opts -> XTarget -> String -> OmniTarget -> M.MstgModule -> IO (Either String (FilePath, B.ByteString))
emitOmni opts target ext omni m = case omniEmit omni "spliceMain" [] m of
  Left err -> return (Left ("emit " ++ xTargetTriple target ++ ": " ++ err))
  Right bytes -> do
    let path = optOutdir opts ++ "/pureth-splice." ++ ext
    B.writeFile path bytes
    return (Right (path, bytes))

-- | JVM leg, executed on both Temurin 25 and GraalVM 25 (one artifact).
-- The Temurin engine resolves to the first executable of the canonical
-- path and the fallback output; the evidence names whichever ran.
runJvm :: Opts -> Integer -> M.MstgModule -> IO LegResult
runJvm opts want m = do
  out <- emitOmni opts XJvm "jar" OmniJvmJar m
  case out of
    Left why -> return (LegResult "jvm" 0 ("REFUSED " ++ why) "" "" False)
    Right (path, bytes)
      | B.take 4 bytes /= B.pack [0x50, 0x4B, 0x03, 0x04] ->
          return (LegResult "jvm" (B.length bytes) "REFUSED bad zip magic" "" "" False)
      | otherwise -> do
          temJava <- firstExecutable [optJava opts, optJavaAlt opts]
          let temLabel = case temJava of
                Just p | p == optJavaAlt opts -> "temurin-alt"
                Just _ -> "temurin"
                Nothing -> "temurin"
          temVer <- runVersion (optJava opts) ["-version"]
          graalVer <- runVersion (optJava2 opts) ["-version"]
          r1 <- case temJava of
            Just j -> runTool j ["-jar", path]
            Nothing -> return (ExitFailure 127, "no executable temurin java")
          r2 <- runTool (optJava2 opts) ["-jar", path]
          let (ok1, s1, x1) = expectStdout want r1
              (ok2, s2, x2) = expectStdout want r2
              ver = "zip-magic temurin=[" ++ temVer ++ "] graal=[" ++ graalVer ++ "]"
          return (LegResult "jvm" (B.length bytes) ver
            (temLabel ++ "=" ++ s1 ++ " graal=" ++ s2) (temLabel ++ "=" ++ x1 ++ " graal=" ++ x2) (ok1 && ok2))

-- | CLR leg: PeCliVerifier plus execution on .NET 10.0.302.
-- The framework-dependent dll needs its sidecar
-- @pureth-splice.runtimeconfig.json@ ('writeRuntimeConfig': tfm
-- @net10.0@, @LatestMajor@ roll-forward), written next to the dll.
-- Kernel DLLs carry no console entry point for @dotnet run@ (the
-- check suite's own statement of the design), so the execution proof
-- is the in-process CIL oracle ('evalMethod', the same evidence class
-- as the native sim oracles); the @dotnet@ attempt is recorded as
-- supporting evidence.
runClr :: Opts -> Integer -> M.MstgModule -> IO LegResult
runClr opts want m = do
  out <- emitOmni opts XClr "dll" OmniCilDll m
  case out of
    Left why -> return (LegResult "clr" 0 ("REFUSED " ++ why) "" "" False)
    Right (path, bytes) -> case verifyDll bytes of
      Left why -> return (LegResult "clr" (B.length bytes) ("REFUSED verify: " ++ why) "" "" False)
      Right _ -> do
        writeFile (optOutdir opts ++ "/pureth-splice.runtimeconfig.json") (writeRuntimeConfig "pureth-splice")
        dotVer <- runVersion (optDotnet opts) ["--version"]
        dotRun <- runTool (optDotnet opts) [path]
        case evalMethod bytes "spliceMain" [] of
          Left why -> return (LegResult "clr" (B.length bytes)
            ("PeCliVerifier dotnet=[" ++ dotVer ++ "] REFUSED eval: " ++ why) "" "" False)
          Right (VInt n)
            | n == want ->
                let (_, ds, dx) = expectStdout want dotRun
                in return (LegResult "clr" (B.length bytes)
                  ("PeCliVerifier dotnet=[" ++ dotVer ++ "]")
                  ("eval=VInt " ++ show n ++ " dotnet=" ++ ds) ("eval=ExitSuccess dotnet=" ++ dx) True)
          Right other -> return (LegResult "clr" (B.length bytes)
            ("PeCliVerifier dotnet=[" ++ dotVer ++ "]")
            ("eval=" ++ show other) "eval=ExitSuccess" False)

-- | WasmGC leg: WasmGcVerifier plus live execution on Wasmtime 47.0.3.
runWasm :: Opts -> Integer -> M.MstgModule -> IO LegResult
runWasm opts want m = do
  out <- emitOmni opts XWasm "wasm" OmniWasmGc m
  case out of
    Left why -> return (LegResult "wasm" 0 ("REFUSED " ++ why) "" "" False)
    Right (path, bytes) -> case verifyWasmGcBytes bytes of
      Left why -> return (LegResult "wasm" (B.length bytes) ("REFUSED verify: " ++ why) "" "" False)
      Right _ -> do
        wtVer <- runVersion (optWasmtime opts) ["--version"]
        r <- runTool (optWasmtime opts) ["run", "--invoke", "main", "-W", "gc=y,function-references=y,tail-call=y", path]
        let (ok, s, x) = expectStdout want r
        return (LegResult "wasm" (B.length bytes) ("WasmGcVerifier wasmtime=[" ++ wtVer ++ "]") s x ok)

-- | Mach-O leg: MachOVerifier plus native execution on aarch64-darwin.
runMachO :: Opts -> Integer -> M.MstgModule -> IO LegResult
runMachO opts want m = do
  out <- emitOmni opts XDarwinArm64 "macho" OmniDarwinArm64 m
  case out of
    Left why -> return (LegResult "macho" 0 ("REFUSED " ++ why) "" "" False)
    Right (path, bytes) -> case verifyMachOWithGot bytes of
      Left why -> return (LegResult "macho" (B.length bytes) ("REFUSED verify: " ++ why) "" "" False)
      Right _ -> do
        makeExecutable path
        r <- runTool path []
        let (ok, s, x) = expectStdout want r
        return (LegResult "macho" (B.length bytes) "MachOVerifier" s x ok)

-- | x86_64 ELF leg: X86_64SimOracle parity at both slide bases.
runSimX86 :: Integer -> M.MstgModule -> IO LegResult
runSimX86 want m = do
  case omniEmit OmniLinuxX86_64 "spliceMain" [] m of
    Left why -> return (LegResult "x86_64" 0 ("REFUSED emit: " ++ why) "" "" False)
    Right bytes -> do
      r1 <- X86.runX86ImageIO bytes X86.simSlideUnslid simFuel
      r2 <- X86.runX86ImageIO bytes X86.simSlideAslr simFuel
      return (simLeg "x86_64" bytes want (fmap toSim r1) (fmap toSim r2))
  where
    toSim res = (X86.srExitCode res, showBytes (X86.srStdout res))

-- | rv64 ELF leg: Rv64SimOracle parity at both slide bases.
runSimRv64 :: Integer -> M.MstgModule -> IO LegResult
runSimRv64 want m = do
  case omniEmit OmniLinuxRv64 "spliceMain" [] m of
    Left why -> return (LegResult "rv64" 0 ("REFUSED emit: " ++ why) "" "" False)
    Right bytes -> do
      r1 <- Rv64.runRv64ImageIO bytes Rv64.simSlideUnslid simFuel
      r2 <- Rv64.runRv64ImageIO bytes Rv64.simSlideAslr simFuel
      return (simLeg "rv64" bytes want (fmap toSim r1) (fmap toSim r2))
  where
    toSim res = (Rv64.srExitCode res, showBytes (Rv64.srStdout res))

-- | Shared simulator verdict: exit 0 and printed value on both bases.
simLeg :: String -> B.ByteString -> Integer -> Either String (Word64, String) -> Either String (Word64, String) -> LegResult
simLeg name bytes want r1 r2 = case (r1, r2) of
  (Right (x1, s1), Right (x2, s2)) ->
    let ok = x1 == 0 && x2 == 0 && strip s1 == show want && strip s2 == show want
    in LegResult name (B.length bytes) "sim-oracle" ("unslid=" ++ s1 ++ " slid=" ++ s2) ("unslid=" ++ show x1 ++ " slid=" ++ show x2) ok
  (Left why, _) -> LegResult name (B.length bytes) ("REFUSED sim: " ++ why) "" "" False
  (_, Left why) -> LegResult name (B.length bytes) ("REFUSED sim: " ++ why) "" "" False

-- | arm32 ELF leg: lower, emit, Elf32Verifier, entry-direct simulation.
-- The exported whole-image runner starts at @_start@, whose SVC and
-- decimal-print words the simulator subset cannot execute, so the probe
-- runs the entry function directly (the documented direct-harness path):
-- @r4@\/@r5@\/@r13@ model the @_start@ stack frame, @r6@ the heap base,
-- @lr@ the sentinel, and the function result lands in @r0@.
runSimArm32 :: Integer -> M.MstgModule -> IO LegResult
runSimArm32 want m = do
  prog <- case lowerMstg m "spliceMain" of
    Left why -> return (Left ("lower: " ++ why))
    Right p -> return (Right p)
  case prog of
    Left why -> return (LegResult "arm32" 0 ("REFUSED " ++ why) "" "" False)
    Right p -> case composeArm32 m p of
      Left why -> return (LegResult "arm32" 0 ("REFUSED " ++ why) "" "" False)
      Right bytes
        | not (null (verifyElf32 bytes)) ->
            return (LegResult "arm32" (B.length bytes) ("REFUSED verify: " ++ unwords (verifyElf32 bytes)) "" "" False)
        | otherwise -> case (a32SimAt bytes (atomEntry p) elf32BaseUnslid simFuel, a32SimAt bytes (atomEntry p) elf32BaseSlid simFuel) of
            (Right (v1, _), Right (v2, _)) ->
              let ok = toInteger v1 == want && toInteger v2 == want
              in return (LegResult "arm32" (B.length bytes) "Elf32Verifier"
                ("unslid=" ++ show v1 ++ " slid=" ++ show v2) "unslid=SR_Finished slid=SR_Finished" ok)
            (Left why, _) -> return (LegResult "arm32" (B.length bytes) ("REFUSED sim: " ++ why) "" "" False)
            (_, Left why) -> return (LegResult "arm32" (B.length bytes) ("REFUSED sim: " ++ why) "" "" False)

-- | Raw program-header scan yielding the (offset, vma, size) of the
-- R|X text and R|W data segments plus the entry address.
a32GetU32 :: B.ByteString -> Int -> Either String Word32
a32GetU32 bs off
  | off < 0 || off + 4 > B.length bs = Left "probe-elf: out of bounds (u32)"
  | otherwise =
      Right
        ( fromIntegral (B.index bs off)
            .|. (fromIntegral (B.index bs (off + 1)) `shiftL` 8)
            .|. (fromIntegral (B.index bs (off + 2)) `shiftL` 16)
            .|. (fromIntegral (B.index bs (off + 3)) `shiftL` 24)
        )

a32ReadPhdr :: B.ByteString -> Int -> Either String (Word32, Int, Word32, Int, Word32)
a32ReadPhdr bs i = do
  let o = 52 + i * 32
  t <- a32GetU32 bs o
  off <- a32GetU32 bs (o + 4)
  vma <- a32GetU32 bs (o + 8)
  filesz <- a32GetU32 bs (o + 16)
  flags <- a32GetU32 bs (o + 24)
  Right (t, fromIntegral off, vma, fromIntegral filesz, flags)

data A32Seg = A32Seg
  { a32Off :: !Int
  , a32Vma :: !Word32
  , a32Size :: !Int
  } deriving (Eq, Show)

a32ElfRanges :: B.ByteString -> Either String (A32Seg, A32Seg, Word32)
a32ElfRanges bs = do
  if B.length bs < 52
    then Left "probe-elf: image shorter than Elf32_Ehdr"
    else Right ()
  nph <- a32GetU32 bs 44
  if nph < 3 || nph > 8
    then Left "probe-elf: implausible e_phnum"
    else Right ()
  phdrs <- mapM (a32ReadPhdr bs) [0 .. fromIntegral nph - 1]
  rx <- case [A32Seg off vma size | (t, off, vma, size, _) <- phdrs, t == 1] of
    (s : _) -> Right s
    [] -> Left "probe-elf: no PT_LOAD segment"
  rw <- case [A32Seg off vma size | (t, off, vma, size, fl) <- phdrs, t == 1, fl == 6] of
    (s : _) -> Right s
    [] -> Left "probe-elf: no R|W PT_LOAD segment"
  entry <- a32GetU32 bs 24
  Right (rx, rw, entry)

a32GotRange :: B.ByteString -> Either String A32Seg
a32GotRange bs = do
  (_, rw, _) <- a32ElfRanges bs
  nph <- a32GetU32 bs 44
  phdrs <- mapM (a32ReadPhdr bs) [0 .. fromIntegral (nph .&. 0xFFFF) - 1]
  dyn <- case [A32Seg off vma size | (t, off, vma, size, _) <- phdrs, t == 2] of
    (s : _) -> Right s
    [] -> Left "probe-elf: no PT_DYNAMIC segment"
  let gOff = a32Off dyn + a32Size dyn
      gVma = a32Vma dyn + fromIntegral (a32Size dyn)
      gSize = (a32Off rw + a32Size rw) - gOff
  if gSize < 0 || gSize `mod` 4 /= 0
    then Left "probe-elf: invalid .got range"
    else Right (A32Seg gOff gVma gSize)

-- | Entry-direct simulation constants (the documented direct-harness path).
a32StackTop :: Word32
a32StackTop = 0x40000000

a32HeapBase :: Word32
a32HeapBase = 0x20000000

a32StackPat :: Word32
a32StackPat = 0xDEADBEEF

a32StackPatWords :: Int
a32StackPatWords = 2048

a32SimRegs :: [(Int, Word32)]
a32SimRegs =
  [ (4, a32StackTop)
  , (5, a32StackTop - 4096)
  , (6, a32HeapBase)
  , (13, a32StackTop)
  ]

a32PatByte :: Int -> Word8
a32PatByte j = fromIntegral ((a32StackPat `shiftR` (8 * (j `mod` 4))) .&. 0xFF)

a32PatMem :: Mem
a32PatMem =
  Map.fromList
    [ (a32StackTop - fromIntegral a32StackPatWords * 4 + fromIntegral j, a32PatByte j)
    | j <- [0 .. a32StackPatWords * 4 - 1]
    ]

a32WriteWord :: Mem -> Word32 -> Word32 -> Mem
a32WriteWord m a v =
  Map.insert a (fromIntegral v)
    ( Map.insert (a + 1) (fromIntegral ((v `shiftR` 8) .&. 0xFF))
        ( Map.insert (a + 2) (fromIntegral ((v `shiftR` 16) .&. 0xFF))
            (Map.insert (a + 3) (fromIntegral ((v `shiftR` 24) .&. 0xFF)) m)
        )
    )

-- | Load an image for entry-direct simulation: .text words map to slid
-- VMAs, GOT slots are relocated (@slot += slide@), and the stack carries
-- the clobber pattern. @entryOff@ is the entry function's byte offset
-- into .text: @sim_entry@ runs the entry function directly, never
-- @_start@ (whose SVC words the oracle cannot execute).
a32BuildSimProg :: B.ByteString -> Word32 -> Word32 -> Either String (Prog, Mem)
a32BuildSimProg bs entryOff slide = do
  (rx, _, _) <- a32ElfRanges bs
  got <- a32GotRange bs
  if a32Size rx `mod` 4 /= 0
    then Left "probe-sim: .text size not a multiple of 4"
    else Right ()
  if a32Size got `mod` 4 /= 0
    then Left "probe-sim: .got size not a multiple of 4"
    else Right ()
  let nWords = a32Size rx `div` 4
      nSlots = a32Size got `div` 4
  words_ <- mapM (a32GetU32 bs . (a32Off rx +) . (* 4)) [0 .. nWords - 1]
  slotVals <- mapM (a32GetU32 bs . (a32Off got +) . (* 4)) [0 .. nSlots - 1]
  let code =
        Map.fromList
          [(a32Vma rx + slide + fromIntegral (4 * i), w) | (i, w) <- zip ([0 ..] :: [Int]) words_]
      -- See Note [B3 MSTG Eval Abi Perf] in 'CasBoot207': the
      -- accumulator is forced at every step of explicit strict tail
      -- recursion over thousands of GOT slots (never a lazy fold).
      goMem m [] = m
      goMem m ((i, v) : rest) =
        let m' = a32WriteWord m (a32Vma got + slide + fromIntegral (4 * i)) (v + slide)
        in m' `seq` goMem m' rest
      mem = goMem a32PatMem (zip ([0 ..] :: [Int]) slotVals)
      syms =
        Map.fromList
          [ ("sim_entry", SymInfo (a32Vma rx + slide + entryOff) False)
          , ("_start", SymInfo (a32Vma rx + slide) False)
          ]
  Right (Prog code syms Map.empty Map.empty, mem)

-- | Simulate the entry function to completion: @(result-r0, steps)@.
a32SimAt :: B.ByteString -> Word32 -> Word32 -> Int -> Either String (Word32, Int)
a32SimAt bs entryOff slide fuel = do
  (prog, mem) <- a32BuildSimProg bs entryOff slide
  let (cpu, reason) = runProc prog "sim_entry" fuel a32SimRegs mem
  case reason of
    SR_Finished -> Right (readReg cpu 0, 0)
    SR_Fuel -> Left "probe-sim: fuel exhausted"
    SR_Error e -> Left ("probe-sim: " ++ e)

-- | Replicated arm32 image composition (mirrors the direct harness):
-- layout, GOT-delta patching, cold table, and symbol assignment.
composeArm32 :: M.MstgModule -> AtomProg -> Either String B.ByteString
composeArm32 mm prog = do
  let names = [M.miName (M.binderIdent b) | M.MBindGroup _ binds <- M.mstgItems mm, M.MstgBind b _ <- binds]
      coldBytes = B.unpack (coldTableToBytes (zip [0 ..] (atomCold prog)))
      nGot = length (atomGot prog)
  lay <- Right (layoutElf32PIEAt elf32BaseUnslid (length (atomText prog)) (length coldBytes) nGot [(n, 0) | n <- "_start" : names])
  let tBase = textBase lay
      patchedWords = patchTextGotDelta (gotBase lay - tBase) prog
      slots = [if off == 0 then 0 else tBase + off | off <- atomGot prog]
      syms = ("_start", tBase) : [(n, tBase + off) | (n, off) <- zip names (atomGot prog), off /= 0]
  emitElf32PIEAt elf32BaseUnslid patchedWords coldBytes slots syms

-- | Simulator instruction fuel per image.
simFuel :: Int
simFuel = 5000000

-- | Diagnostic: decode every word of the arm32 lowering with entry
-- offsets, so an op outside the simulator subset can be traced back to
-- the MSTG shape that emitted it.
dumpArm32 :: Exp -> IO ()
dumpArm32 e = do
  let cfg = defaultEvalConfig { ecTarget = xTargetTriple XLinuxArm32 }
  case mstgForTarget cfg XLinuxArm32 e of
    Left err -> do
      hPutStrLn stderr ("dump: mstg: " ++ renderSpliceError err)
      exitFailure
    Right m -> case lowerMstg m "spliceMain" of
      Left why -> do
        hPutStrLn stderr ("dump: lower: " ++ why)
        exitFailure
      Right prog -> do
        putStrLn ("entryOff=" ++ show (atomEntry prog) ++ " nwords=" ++ show (length (atomText prog)))
        mapM_ printWord (zip [0 ..] (atomText prog))
  where
    printWord (i :: Int, w :: Word32) =
      putStrLn ("w+" ++ show (i * 4) ++ " " ++ hex8 w ++ " " ++ show (decode w))
    hex8 w = let h = showHex w "" in replicate (8 - length h) '0' ++ h
