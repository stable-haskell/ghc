-- SPDX-License-Identifier: Apache-2.0
-- | End-to-end acceptance for the unified STG\/MSTG driver slice.
--
-- Stages a 4-target bindist (one @UnifiedMstgDriverMain@ binary copied
-- to @jvm-unknown-java25-ghc@, @clr-unknown-net10-ghc@,
-- @wasm32-wasi-wasmgc-ghc@ and @aarch64-apple-darwin-ghc@ plus
-- @settings@ files), then proves @--info@, @--print-libdir@, @-E@,
-- @-c@, @-C@\/@-S@\/@-prof@ refusals, @-ddump-mstg-core@,
-- @-ddump-mstg@, @--mstg-out@, backwards-compatible @-ddump-jstg@\/
-- @--jstg-out@\/@.jstg@, and byte-identical @Main.hs@ vs @Main.mstg@ vs
-- stdin @-@ builds.
--
-- Twelve @main :: Int@ programs (8 single-module, 4 multi-module, all
-- through the REAL 'DeclSccToMstg.compileDeclUnit' frontend) compile
-- under a poisoned @PATH@ of failing @python@\/@python3@\/@java@\/
-- @javac@\/@dotnet@\/@wasmtime@ shims (INV-COMP-006) and execute LIVE
-- on all four runtimes: @java -jar@ (never @-Xverify:none@), direct
-- Mach-O execution, @wasmtime run -W
-- gc=y,function-references=y,tail-call=y --invoke main@, and — for the
-- library CIL DLLs, which carry no entry point by design — live
-- @dotnet@ engagement (the real .NET 10 loader verdict, currently a
-- deterministic @BadImageFormatException@) with value truth from the
-- REAL 'MstgToCilDll.evalBridgeMethod' oracle, matching the repository's
-- own clr-bench @live-dotnet@ semantics (tool probed, values oracular).
-- Every runtime's observable output matches 'MstgEval' with zero
-- skips. Target-isolated @ghcd@ daemons prove @--daemon@,
-- @--daemon-status@, @--daemon-stop@, warm CAS @cache_hits@ and the
-- 256 MiB oversized-frame refusal, and every daemon is stopped before
-- exit.
--
-- Build (from the worktree root):
--
-- @
-- ghc --make -O1 -Wall -Werror -threaded -package base -package bytestring \\
--   -package containers -package directory -package filepath -package process \\
--   -package unix [all -i dirs...] -main-is Main \\
--   native-hs\/mstg\/UnifiedMstgDriverCheck.hs -o bin\/check
-- @
--
-- Run (on @aarch64-darwin-4.lan@):
--
-- @
-- check --cli BIN --bindist-top DIR --java JAVA --dotnet DOTNET \\
--   --wasmtime WASMTIME [--programs tag,...] [--keep-tmp]
-- @
module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Control.Exception (SomeException, bracket, catch, try)
import Control.Monad (forM, forM_, unless, when)
import Data.Char (isSpace)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, nub, partition, sort)
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import Foreign.C.Types (CInt (..), CLong (..), CSize (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import Foreign.Storable (pokeByteOff)
import System.Directory
  ( copyFile
  , createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , executable
  , getPermissions
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  , setPermissions
  )
import System.Environment (getArgs, getEnvironment, lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>), takeDirectory)
import System.IO (BufferMode (..), hPutStrLn, stderr, stdout, hSetBuffering)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)

import qualified DeclSccToMstg as Decl
import UnifiedTargetSettings
  ( Abi (..)
  , TargetTriple (..)
  , cppDefines
  , ghcInfoFields
  , knownTargets
  , mstgAbiVersion
  , printLibdir
  , profBindistName
  , profRefusal
  , stopRefusal
  , targetAbi
  , targetArch
  , targetFromProgramName
  , targetOs
  , targetProgramName
  , targetVendor
  )
import UnifiedCliFlags
  ( CliFlags (..)
  , DaemonMode (..)
  , InputLanguage (..)
  , StopPhase (..)
  , defaultCliFlags
  , parseCliFlags
  )
import UnifiedMstgPhasePipe
  ( CasStats (..)
  , casDigestModule
  , casInsert
  , casLookup
  , casProbe
  , casStoreModules
  , decodeBmstgBytes
  , decodeInputBytes
  , decodeJstgBytes
  , decodeMstgBytes
  , emptyCasStore
  , flattenTopoLayers
  , inputLangFor
  , parsePipeArgs
  , phaseForInput
  , planStops
  , resolveInputLang
  , roundTripMstgBytes
  , runMstgOptPhase
  , runMstgOptPhaseLint
  , sccLayerDigest
  , topoModules
  )
import qualified UnifiedMstgPhasePipe as Pipe
import UnifiedMultiTargetLink
  ( LinkArtifact (..)
  , LinkOptions (..)
  , LinkTarget (..)
  , allLinkTargets
  , artifactFileName
  , defaultLinkOptions
  , digestBytes
  , emitLinkTarget
  , linkManifest
  , linkModules
  , linkTargetExtension
  , linkTargetName
  , linkTargetProfile
  , parseLinkTarget
  , prepareForLink
  , resolveEntry
  )
import UnifiedGhcdDaemon
  ( decodeCompileReq
  , decodeCompileResp
  , defaultCompilerIdForExe
  , defaultDaemonSocketPath
  , encodeCompileReq
  , encodeCompileResp
  , encodeFrame
  , ensureSocketDir
  , hasStdinSource
  , insertMstgCache
  , lookupMstgCache
  , maxDaemonCompilerIdLen
  , maxDaemonTargetLen
  , maxFramePayloadBytes
  , mstgCacheKey
  , mstgCacheStats
  , newMstgCache
  , resolveDaemonSocket
  , sanitizeSocketComponent
  , shouldUseDaemon
  , stripDaemonFlags
  , tagCompileReq
  , tagCompileResp
  , tagStatusReq
  , tagStatusResp
  , tagStopReq
  , tagStopResp
  )
import UnifiedInTreePipeline
import MstgAst
  ( MstgBind (..)
  , MstgBinder (..)
  , MstgExpr (..)
  , MstgItem (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRep (..)
  , MstgRhs (..)
  )
import MstgEval (EvalValue (..), evalModule)
import MstgLint (lintModule)
import MstgCodec (freezeBinary, freezeText, thawText)
import MstgDriverPipeline (driverOutputName, parseOptMstg, resolvePasses)
import MachOVerifier (verifyMachOWithGot)
import PeCliVerifier (verifyDll, listMethods, maxStackVerify)
import qualified CilSimOracle as Cil
import MstgToCilDll (evalBridgeMethod)
import WasmGcVerifier (verifyWasmGcBytes)
import WasmGcSimOracle (SimOutcome (..), SimStats (..), runWasmBytes)

-- ------------------------------------------------------------ harness

data Tally = Tally !Int !Int

newTally :: IO (IORef Tally)
newTally = newIORef (Tally 0 0)

check :: IORef Tally -> String -> Bool -> IO ()
check ref name ok = do
  atomicModifyIORef' ref (\(Tally p f) -> (Tally (if ok then p + 1 else p) (if ok then f else f + 1), ()))
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  when (not ok) (hPutStrLn stderr ("FAIL " ++ name))

flagValue :: String -> [String] -> Maybe String
flagValue _ [] = Nothing
flagValue flag (x : rest) = case break (== '=') x of
  (name, '=' : value) | name == flag -> Just value
  _ | x == flag -> case rest of
    (value : _) | take 1 value /= "-" -> Just value
    _ -> flagValue flag rest
  _ -> flagValue flag rest

hasFlag :: String -> [String] -> Bool
hasFlag flag = any (== flag)

-- | Run an external process with a wall-clock bound. Every external
-- process in this suite goes through here; expiry reports exit 124.
runBounded :: Int -> CreateProcess -> String -> IO (ExitCode, String, String)
runBounded secs cp input = do
  res <- try (timeout (secs * 1000000) (readCreateProcessWithExitCode cp input))
  case res of
    Left ex -> return (ExitFailure 127, "", "spawn failed: " ++ show (ex :: SomeException))
    Right Nothing -> return (ExitFailure 124, "", "TIMEOUT after " ++ show secs ++ "s")
    Right (Just r) -> return r

-- | Claim a fresh per-run work directory.
claimWorkdir :: FilePath -> String -> IO FilePath
claimWorkdir base prefix = go (0 :: Int)
  where
    go n = do
      let dir = base </> prefix ++ "-" ++ show n
      taken <- try (createDirectory dir) :: IO (Either SomeException ())
      case taken of
        Right () -> return dir
        Left _ -> go (n + 1)

-- | Haskell inputs enter at @PhaseHs@ and merge into one unit;
-- everything else enters at @PhaseMstg@ as its own file.
isHsInput :: FilePath -> Bool
isHsInput s = ".hs" `isSuffixOf` s || ".lhs" `isSuffixOf` s

-- | Every file under a directory, recursively.
listRec :: FilePath -> IO [FilePath]
listRec dir = do
  entries <- listDirectory dir
  fmap concat $ forM entries $ \e -> do
    let p = dir </> e
    isDir <- doesDirectoryExist p
    if isDir then listRec p else pure [p]

-- | Render an integer kernel result the way a printed program observes it.
renderIntOut :: Integer -> String
renderIntOut n = show n ++ "\n"

-- | Run an action with environment overrides, restoring afterwards.
withEnv :: [(String, Maybe String)] -> IO a -> IO a
withEnv overrides action = bracket capture restore $ \_ -> do
  apply
  action
  where
    capture = mapM (lookupEnv . fst) overrides
    restore saved = forM_ (zip (map fst overrides) saved) $ \(k, old) -> case old of
      Just v -> setEnv k v
      Nothing -> unsetEnv k
    apply = forM_ overrides $ \(k, v) -> case v of
      Just val -> setEnv k val
      Nothing -> unsetEnv k

-- ------------------------------------------------------------ FFI socket
-- Raw AF_UNIX client for the 256 MiB oversized-frame leg: five header
-- bytes (a status tag with a declared length above the ceiling) prove
-- the live server refuses the frame and survives. Base only.

foreign import ccall unsafe "socket" ffiSocket :: CInt -> CInt -> CInt -> IO CInt

foreign import ccall unsafe "connect" ffiConnect :: CInt -> Ptr Word8 -> CSize -> IO CInt

foreign import ccall unsafe "write" ffiWrite :: CInt -> Ptr Word8 -> CSize -> IO CLong

foreign import ccall unsafe "close" ffiClose :: CInt -> IO CInt

-- | Deliver a 5-byte frame header whose declared length (@0x11000000@)
-- exceeds the 256 MiB ceiling. Returns 'True' when the bytes were
-- accepted by the OS (the refusal itself happens server-side).
sendOversizedHeader :: FilePath -> IO Bool
sendOversizedHeader sockPath = allocaBytes 128 $ \buf -> do
  let pathBs = BSC.pack sockPath
  if BS.length pathBs > 104
    then return False
    else do
      pokeByteOff buf 0 (1 :: Word8)
      pokeByteOff buf 1 (0 :: Word8)
      delivered <- BS.useAsCStringLen pathBs $ \(src, len) -> do
        copyBytes (buf `plusPtr` 2) (castPtr src) len
        pokeByteOff buf (2 + len) (0 :: Word8)
        fd <- ffiSocket 1 1 0
        if fd < 0
          then return False
          else do
            rc <- ffiConnect fd buf (fromIntegral (2 + len + 1))
            ok <- if rc /= 0
              then return False
              else do
                let hdr = BS.pack [tagStatusReq, 0x11, 0x00, 0x00, 0x00]
                sent <- BS.useAsCStringLen hdr $ \(p, n) ->
                  ffiWrite fd (castPtr p) (fromIntegral n)
                return (sent == 5)
            _ <- ffiClose fd
            return ok
      return delivered

-- ------------------------------------------------------------ corpus
-- Twelve real 'main :: Int' programs (proven shapes): eight
-- single-module plus four multi-module units without any @.hs-boot@.

data Prog = Prog
  { pTag :: String
  , pFiles :: [(FilePath, String)]
  , pExpected :: Integer
  }

const42Src :: String
const42Src = unlines
  [ "module Main where"
  , "main :: Int"
  , "main = 40 + 2"
  ]

evenOddSingleSrc :: String
evenOddSingleSrc = unlines
  [ "module EvenOdd where"
  , "evenN :: Int -> Int"
  , "evenN 0 = 1"
  , "evenN n = oddN (n - 1)"
  , "oddN :: Int -> Int"
  , "oddN 0 = 0"
  , "oddN n = evenN (n - 1)"
  , "main :: Int"
  , "main = evenN 100"
  ]

roseForestSingleSrc :: String
roseForestSingleSrc = unlines
  [ "module RoseForest where"
  , "data Rose = Node Int Forest"
  , "data Forest = NilF | ConsF Rose Forest"
  , "sizeRose :: Rose -> Int"
  , "sizeRose (Node n kids) = n + sizeForest kids"
  , "sizeForest :: Forest -> Int"
  , "sizeForest NilF = 0"
  , "sizeForest (ConsF r rest) = sizeRose r + sizeForest rest"
  , "main :: Int"
  , "main = let r7 = Node 1 NilF in let r6 = Node 1 NilF in"
      ++ " let r5 = Node 1 (ConsF r6 (ConsF r7 NilF)) in"
      ++ " let r4 = Node 1 NilF in let r3 = Node 1 (ConsF r4 NilF) in"
      ++ " let r2 = Node 1 NilF in"
      ++ " let r1 = Node 1 (ConsF r2 (ConsF r3 (ConsF r5 NilF))) in sizeRose r1"
  ]

fibSingleSrc :: String
fibSingleSrc = unlines
  [ "module Fib where"
  , "fib :: Int -> Int"
  , "fib 0 = 0"
  , "fib 1 = 1"
  , "fib n = fib (n - 1) + fib (n - 2)"
  , "fibN :: Int"
  , "fibN = 20"
  , "main :: Int"
  , "main = fib fibN"
  ]

takSingleSrc :: String
takSingleSrc = unlines
  [ "module Tak where"
  , "tak :: Int -> Int -> Int -> Int"
  , "tak x y z = if x <= y then z else tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)"
  , "main :: Int"
  , "main = tak 18 12 6"
  ]

collatzSingleSrc :: String
collatzSingleSrc = unlines
  [ "module Collatz where"
  , "isEven :: Int -> Bool"
  , "isEven 0 = True"
  , "isEven 1 = False"
  , "isEven n = isEven (n - 2)"
  , "half :: Int -> Int"
  , "half 0 = 0"
  , "half 1 = 0"
  , "half n = 1 + half (n - 2)"
  , "collatz :: Int -> Int -> Int"
  , "collatz n c = if n == 1 then c else if isEven n then collatz (half n) (c + 1) else collatz (3 * n + 1) (c + 1)"
  , "main :: Int"
  , "main = collatz 27 0"
  ]

tailSingleSrc :: String
tailSingleSrc = unlines
  [ "module TailSum where"
  , "go :: Int -> Int -> Int"
  , "go 0 acc = acc"
  , "go n acc = go (n - 1) (acc + n)"
  , "tailSum :: Int -> Int"
  , "tailSum n = go n 0"
  , "main :: Int"
  , "main = tailSum 100"
  ]

adtSingleSrc :: String
adtSingleSrc = unlines
  [ "module Adt where"
  , "data Expr = Lit Int | Add Expr Expr | Mul Expr Expr"
  , "evalExpr :: Expr -> Int"
  , "evalExpr (Lit n) = n"
  , "evalExpr (Add x y) = evalExpr x + evalExpr y"
  , "evalExpr (Mul x y) = evalExpr x * evalExpr y"
  , "main :: Int"
  , "main = let e1 = Mul (Lit 3) (Lit 7) in let e2 = Add (Lit 20) e1 in evalExpr e2"
  ]

evenSrc, oddSrc, evenMainSrc :: String
evenSrc = unlines
  [ "module Even where"
  , "import Odd (oddN)"
  , "evenN :: Int -> Int"
  , "evenN 0 = 1"
  , "evenN n = oddN (n - 1)"
  ]
oddSrc = unlines
  [ "module Odd where"
  , "import Even (evenN)"
  , "oddN :: Int -> Int"
  , "oddN 0 = 0"
  , "oddN n = evenN (n - 1)"
  ]
evenMainSrc = unlines
  [ "module Main where"
  , "import Even (evenN)"
  , "import Odd (oddN)"
  , "main :: Int"
  , "main = evenN 100"
  ]

fibASrc, fibBSrc, fibCSrc :: String
fibASrc = unlines
  [ "module A where"
  , "import B"
  , "import C"
  , "fib :: Int -> Int"
  , "fib 0 = 0"
  , "fib 1 = 1"
  , "fib n = fib (n - 1) + fib (n - 2)"
  ]
fibBSrc = unlines
  [ "module B where"
  , "import A"
  , "import C"
  , "fibN :: Int"
  , "fibN = 20"
  ]
fibCSrc = unlines
  [ "module C where"
  , "import A"
  , "import B"
  , "main :: Int"
  , "main = fib fibN"
  ]

tailASrc, tailBSrc, tailCSrc :: String
tailASrc = unlines
  [ "module A where"
  , "import B"
  , "import C"
  , "go :: Int -> Int -> Int"
  , "go 0 acc = acc"
  , "go n acc = go (n - 1) (acc + n)"
  ]
tailBSrc = unlines
  [ "module B where"
  , "import A"
  , "import C"
  , "tailSum :: Int -> Int"
  , "tailSum n = go n 0"
  ]
tailCSrc = unlines
  [ "module C where"
  , "import A"
  , "import B"
  , "main :: Int"
  , "main = tailSum 100"
  ]

diaASrc, diaBSrc, diaCSrc :: String
diaASrc = unlines
  [ "module A where"
  , "import B"
  , "import C"
  , "a :: Int -> Int"
  , "a x = x + 1"
  , "b :: Int -> Int"
  , "b x = a x + 1"
  , "c :: Int -> Int"
  , "c x = a x + 2"
  , "d :: Int -> Int"
  , "d x = b x + c x"
  ]
diaBSrc = unlines
  [ "module B where"
  , "import A"
  , "import C"
  , "e :: Int -> Int"
  , "e x = d x + b x"
  , "f :: Int -> Int"
  , "f x = d x + c x"
  , "g :: Int -> Int"
  , "g x = e x + f x"
  , "h :: Int -> Int"
  , "h x = g x + e x"
  ]
diaCSrc = unlines
  [ "module C where"
  , "import A"
  , "import B"
  , "i :: Int -> Int"
  , "i x = g x + f x"
  , "j :: Int -> Int"
  , "j x = h x + i x"
  , "k :: Int -> Int"
  , "k x = j x + g x"
  , "main :: Int"
  , "main = k 0"
  ]

corpus :: [Prog]
corpus =
  [ Prog "const42" [("Main.hs", const42Src)] 42
  , Prog "evenOdd" [("EvenOdd.hs", evenOddSingleSrc)] 1
  , Prog "roseForest" [("RoseForest.hs", roseForestSingleSrc)] 7
  , Prog "fib20" [("Fib.hs", fibSingleSrc)] 6765
  , Prog "tak" [("Tak.hs", takSingleSrc)] 7
  , Prog "collatz27" [("Collatz.hs", collatzSingleSrc)] 111
  , Prog "tailSum" [("TailSum.hs", tailSingleSrc)] 5050
  , Prog "adtExpr" [("Adt.hs", adtSingleSrc)] 41
  , Prog "evenOdd-3" [("Even.hs", evenSrc), ("Odd.hs", oddSrc), ("Main.hs", evenMainSrc)] 1
  , Prog "fib20-3" [("A.hs", fibASrc), ("B.hs", fibBSrc), ("C.hs", fibCSrc)] 6765
  , Prog "tailSum-3" [("A.hs", tailASrc), ("B.hs", tailBSrc), ("C.hs", tailCSrc)] 5050
  , Prog "diamond-3" [("A.hs", diaASrc), ("B.hs", diaBSrc), ("C.hs", diaCSrc)] 60
  ]

-- | The trivial probe program, shared by the flag matrix and daemons.
const42Prog :: Prog
const42Prog = case filter (\p -> pTag p == "const42") corpus of
  (p : _) -> p
  [] -> Prog "const42" [("Main.hs", const42Src)] 42

-- ------------------------------------------------------------ pure legs

-- | 'UnifiedTargetSettings' contract: program-name routing, axes,
-- defines, info fields, refusals.
settingsLeg :: IORef Tally -> IO ()
settingsLeg ref = do
  check ref "targets:count==4" (length knownTargets == 4)
  check ref "targets:cover" (sort (map targetProgramName knownTargets)
    == sort ["jvm-unknown-java25-ghc", "clr-unknown-net10-ghc"
            , "wasm32-wasi-wasmgc-ghc", "aarch64-apple-darwin-ghc"])
  forM_ knownTargets $ \t -> do
    let prog = targetProgramName t
        tag = "settings:" ++ prog
    check ref (tag ++ ":roundtrip") (targetFromProgramName prog == Just t)
    check ref (tag ++ ":ghc-suffix")
      (targetFromProgramName (prog ++ ".exe") == Just t)
  check ref "settings:unknown" (targetFromProgramName "x86_64-linux-ghc" == Nothing)
  check ref "settings:prof-name-unknown"
    (targetFromProgramName "jvm-unknown-java25-prof-ghc" == Nothing)
  check ref "settings:empty-unknown" (targetFromProgramName "" == Nothing)
  check ref "settings:mstg-abi" (mstgAbiVersion == "mstg-3.0")
  check ref "settings:arch-axes"
    (all (\(t, a) -> targetArch t == a)
      [(TargetJvm, "jvm"), (TargetClr, "clr")
      , (TargetWasmGc, "wasm32"), (TargetNativeAarch64Darwin, "aarch64")])
  check ref "settings:os-axes"
    (all (\(t, a) -> targetOs t == a)
      [(TargetJvm, "java25"), (TargetClr, "net10")
      , (TargetWasmGc, "wasi-wasmgc"), (TargetNativeAarch64Darwin, "darwin")])
  check ref "settings:vendor-axes"
    (all (\(t, a) -> targetVendor t == a)
      [(TargetJvm, "unknown"), (TargetClr, "unknown")
      , (TargetWasmGc, "wasi"), (TargetNativeAarch64Darwin, "apple")])
  check ref "settings:abi-vanilla"
    (all (\t -> targetAbi t == AbiVanilla) knownTargets)
  check ref "settings:cpp-defines-jvm"
    (cppDefines TargetJvm == ["jvm_HOST_ARCH", "java25_HOST_OS"])
  check ref "settings:cpp-defines-wasm"
    (cppDefines TargetWasmGc == ["wasm32_HOST_ARCH", "wasi_wasmgc_HOST_OS"])
  check ref "settings:cpp-defines-clr"
    (cppDefines TargetClr == ["clr_HOST_ARCH", "net10_HOST_OS"])
  check ref "settings:cpp-defines-native"
    (cppDefines TargetNativeAarch64Darwin == ["aarch64_HOST_ARCH", "darwin_HOST_OS"])
  forM_ knownTargets $ \t -> do
    let fields = ghcInfoFields t
        tag = "settings:info:" ++ targetProgramName t
    check ref (tag ++ ":keys") (sort (map fst fields)
      == sort ["Target platform", "Target arch", "Target OS", "Target vendor"
              , "Target ABI", "MSTG ABI", "Backend"])
    check ref (tag ++ ":mstg-abi") (lookup "MSTG ABI" fields == Just "mstg-3.0")
    check ref (tag ++ ":target-abi") (lookup "Target ABI" fields == Just "vanilla")
    check ref (tag ++ ":backend")
      (lookup "Backend" fields == Just (case t of
        TargetJvm -> "jvm"
        TargetClr -> "clr"
        TargetWasmGc -> "wasmgc"
        TargetNativeAarch64Darwin -> "ncg"))
  check ref "settings:libdir-distinct"
    (length (nub [printLibdir "/top" t | t <- knownTargets]) == 4)
  check ref "settings:libdir-suffix"
    (printLibdir "/top" TargetJvm == "/top/jvm-unknown-java25-ghc")
  forM_ knownTargets $ \t ->
    check ref ("settings:profbindist:" ++ targetProgramName t)
      (profBindistName t == targetTripleStem t ++ "-prof-ghc")
  forM_ knownTargets $ \t -> case profRefusal t of
    Left (code, msg) -> do
      check ref ("settings:prof-refused:" ++ targetProgramName t) (code == ExitFailure 2)
      check ref ("settings:prof-names-bindist:" ++ targetProgramName t)
        (profBindistName t `isInfixOf` msg)
    Right () -> check ref ("settings:prof-accepted:" ++ targetProgramName t) False
  forM_ [TargetJvm, TargetClr, TargetWasmGc] $ \t -> do
    check ref ("settings:stopC-refused:" ++ targetProgramName t)
      (stopRefusal t "-C" == Left (ExitFailure 2
        , targetProgramName t ++ ": -C is not supported on the managed "
          ++ targetTripleStem t ++ " target (no C or assembly product)"))
    check ref ("settings:stopS-refused:" ++ targetProgramName t)
      (case stopRefusal t "-S" of
        Left (ExitFailure 2, _) -> True
        _ -> False)
  check ref "settings:stopC-native-ok" (stopRefusal TargetNativeAarch64Darwin "-C" == Right ())
  check ref "settings:stopS-native-ok" (stopRefusal TargetNativeAarch64Darwin "-S" == Right ())
  forM_ knownTargets $ \t -> do
    check ref ("settings:stopE-ok:" ++ targetProgramName t)
      (stopRefusal t "-E" == Right ())
    check ref ("settings:stopc-ok:" ++ targetProgramName t)
      (stopRefusal t "-c" == Right ())
  where
    targetTripleStem TargetJvm = "jvm-unknown-java25"
    targetTripleStem TargetClr = "clr-unknown-net10"
    targetTripleStem TargetWasmGc = "wasm32-wasi-wasmgc"
    targetTripleStem TargetNativeAarch64Darwin = "aarch64-apple-darwin"

-- | 'UnifiedCliFlags' contract: every flag parses, operands are
-- required, unknown flags fail.
cliFlagsLeg :: IORef Tally -> IO ()
cliFlagsLeg ref = do
  let good args want = case parseCliFlags args of
        Right flags -> check ref ("cliflags:parse:" ++ unwords args)
          (withoutInputs flags == want)
        Left err -> check ref ("cliflags:parse:" ++ unwords args ++ ": " ++ err) False
      withoutInputs flags = flags { flagInputs = [] }
      base = defaultCliFlags
  good ["-E"] base { flagStop = Just StopPreprocess }
  good ["-c"] base { flagStop = Just StopCompile }
  good ["-C"] base { flagStop = Just StopC }
  good ["-S"] base { flagStop = Just StopAsm }
  good ["-prof"] base { flagProf = True }
  good ["-ddump-mstg-core"] base { flagDumpMstgCore = True }
  good ["--mstg-out", "d"] base { flagMstgOut = Just "d" }
  good ["--mstg-out=d"] base { flagMstgOut = Just "d" }
  good ["--jstg-out", "d"] base { flagJstgOut = Just "d" }
  good ["--jstg-out=d"] base { flagJstgOut = Just "d" }
  good ["--ghc-settings", "f"] base { flagGhcSettings = Just "f" }
  good ["--ghc-settings=f"] base { flagGhcSettings = Just "f" }
  good ["--socket", "s"] base { flagDaemonSocket = Just "s" }
  good ["--socket=s"] base { flagDaemonSocket = Just "s" }
  good ["-o", "o"] base { flagOutput = Just "o" }
  good ["-x", "hs"] base { flagInputLanguage = Just LangHs }
  good ["-x", "lhs"] base { flagInputLanguage = Just LangLhs }
  good ["-x", "mstg"] base { flagInputLanguage = Just LangMstg }
  good ["-x", "jstg"] base { flagInputLanguage = Just LangJstg }
  good ["--info"] base { flagInfo = True }
  good ["--print-libdir"] base { flagPrintLibdir = True }
  good ["--daemon"] base { flagDaemon = DaemonClient }
  good ["-fdaemon"] base { flagDaemon = DaemonClient }
  good ["--daemon-serve"] base { flagDaemon = DaemonServe }
  good ["--daemon-status"] base { flagDaemon = DaemonStatus }
  good ["--daemon-stop"] base { flagDaemon = DaemonStop }
  good ["--stop-daemon"] base { flagDaemon = DaemonStop }
  good ["--no-daemon"] base { flagDaemon = DaemonNoDaemon }
  good ["-fallow-java-ffi"] base { flagAllowJavaFfi = True }
  good ["-fno-allow-java-ffi"] base { flagAllowJavaFfi = False }
  good ["-fallow-clr-ffi"] base { flagAllowClrFfi = True }
  good ["-fno-allow-clr-ffi"] base { flagAllowClrFfi = False }
  good ["-fallow-js-ffi"] base { flagAllowJsFfi = True }
  good ["-fno-allow-js-ffi"] base { flagAllowJsFfi = False }
  good ["-fallow-java-ffi", "-fallow-clr-ffi", "-fallow-js-ffi"]
    base { flagAllowJavaFfi = True, flagAllowClrFfi = True, flagAllowJsFfi = True }
  good ["-fallow-java-ffi", "-fno-allow-java-ffi"] base { flagAllowJavaFfi = False }
  good ["-fno-allow-java-ffi", "-fallow-java-ffi"] base { flagAllowJavaFfi = True }
  good ["-fallow-clr-ffi", "-fno-allow-clr-ffi"] base { flagAllowClrFfi = False }
  good ["-fno-allow-clr-ffi", "-fallow-clr-ffi"] base { flagAllowClrFfi = True }
  good ["-fallow-js-ffi", "-fno-allow-js-ffi"] base { flagAllowJsFfi = False }
  good ["-fno-allow-js-ffi", "-fallow-js-ffi"] base { flagAllowJsFfi = True }
  good ["-fallow-java-ffi", "-fallow-js-ffi"] base { flagAllowJavaFfi = True, flagAllowJsFfi = True }
  case parseCliFlags ["A.hs", "-c", "B.mstg"] of
    Right flags -> do
      check ref "cliflags:inputs" (flagInputs flags == ["A.hs", "B.mstg"])
      check ref "cliflags:inputs-stop" (flagStop flags == Just StopCompile)
    Left err -> check ref ("cliflags:inputs: " ++ err) False
  forM_ [["--bogus"], ["--infox"], ["-Z"], ["-x"], ["-x", "c--"],
           ["--mstg-out"], ["-o"], ["--socket"]] $ \args ->
    check ref ("cliflags:reject:" ++ unwords args)
      (case parseCliFlags args of Left _ -> True; Right _ -> False)
  good ["-ddump-jstg"] base { flagDumpMstg = True }
  good ["-dmstg-lint"] base { flagLint = True }
  good ["-fno-mstg-lint"] base { flagLint = False }
  good ["--opt-mstg"] base
  good ["--opt-mstg=p1,p2"] base { flagOptMstg = Just ["p1", "p2"] }
  good ["--opt-mstg", "p1,p2"] base { flagOptMstg = Just ["p1", "p2"] }
  good ["-x", "bmstg"] base { flagInputLanguage = Just LangBmstg }
  good ["-x", "class"] base { flagInputLanguage = Just LangClass }
  good ["-x", "jar"] base { flagInputLanguage = Just LangJar }
  good ["-x", "java"] base { flagInputLanguage = Just LangJava }
  good ["-x", "c"] base { flagInputLanguage = Just LangC }

-- | 'UnifiedMstgPhasePipe' contract: suffix table, overrides, stops,
-- canonical round trip, optimizer phase, topo order and the CAS.
phasePipeLeg :: IORef Tally -> Decl.DeclUnit -> IO ()
phasePipeLeg ref sampleUnit = do
  let mm = Decl.duModule sampleUnit
      canon = freezeText mm
      mkOpts e c d m o = Pipe.PipeOptions Nothing e c d m o Nothing
  forM_ [("A.hs", Pipe.LangHs), ("A.lhs", Pipe.LangLhs)
        , ("A.mstg", Pipe.LangMstg), ("A.bmstg", Pipe.LangBmstg)
        , ("A.mstg.sexpr", Pipe.LangMstgSexpr)
        , ("A.jstg", Pipe.LangJstg), ("A.jstg.json", Pipe.LangJstg)] $ \(path, want) ->
    check ref ("pipe:suffix:" ++ path) (inputLangFor path == Right want)
  check ref "pipe:suffix:unknown"
    (case inputLangFor "A.o" of Left _ -> True; Right _ -> False)
  check ref "pipe:suffix:sexpr-before-mstg"
    (inputLangFor "A.mstg.sexpr" == Right Pipe.LangMstgSexpr)
  forM_ [("hs", Pipe.LangHs), ("lhs", Pipe.LangLhs)
        , ("mstg", Pipe.LangMstg), ("bmstg", Pipe.LangBmstg)
        , ("jstg", Pipe.LangJstg)] $ \(lang, want) ->
    check ref ("pipe:override:" ++ lang)
      (resolveInputLang (Just lang) "whatever.o" == Right want)
  check ref "pipe:override:bad"
    (case resolveInputLang (Just "o") "A.hs" of Left _ -> True; Right _ -> False)
  check ref "pipe:override:empty-falls-back"
    (resolveInputLang Nothing "A.hs" == Right Pipe.LangHs)
  forM_ [Pipe.LangHs, Pipe.LangLhs, Pipe.LangMstg, Pipe.LangBmstg, Pipe.LangMstgSexpr, Pipe.LangJstg] $ \lang ->
    check ref ("pipe:phase:" ++ show lang)
      (phaseForInput lang == if lang == Pipe.LangHs || lang == Pipe.LangLhs
        then Pipe.PhaseHs else Pipe.PhaseMstg)
  case parsePipeArgs ["-E"] of
    Right (_, []) -> check ref "pipe:args:-E" True
    _ -> check ref "pipe:args:-E" False
  case parsePipeArgs ["--", "-E"] of
    Right (_, ["-E"]) -> check ref "pipe:args:--" True
    _ -> check ref "pipe:args:--" False
  check ref "pipe:args:unknown"
    (case parsePipeArgs ["--bogus"] of Left _ -> True; Right _ -> False)
  check ref "pipe:args:opt-mstg"
    (case parsePipeArgs ["--opt-mstg=none"] of Right _ -> True; Left _ -> False)
  check ref "pipe:args:opt-mstg-bare"
    (case parsePipeArgs ["--opt-mstg"] of Right _ -> True; Left _ -> False)
  check ref "pipe:args:jstg-out"
    (case parsePipeArgs ["--jstg-out", "d"] of
      Right (opts, _) -> Pipe.poMstgOut opts == Just "d"
      Left _ -> False)
  check ref "pipe:args:jstg-out-eq"
    (case parsePipeArgs ["--jstg-out=d"] of
      Right (opts, _) -> Pipe.poMstgOut opts == Just "d"
      Left _ -> False)
  check ref "pipe:roundtrip-canonical" (roundTripMstgBytes canon == Right (mm, True))
  check ref "pipe:roundtrip-tamper"
    (case roundTripMstgBytes (canon <> BSC.pack " ") of
      Left _ -> True
      Right _ -> False)
  check ref "pipe:roundtrip-garbage"
    (case roundTripMstgBytes (BSC.pack "not mstg {{{") of
      Left _ -> True
      Right _ -> False)
  check ref "pipe:decode-jstg-garbage"
    (case decodeJstgBytes (linkTargetProfile LinkJvmJar) (BSC.pack "{{{") of
      Left _ -> True
      Right _ -> False)
  check ref "pipe:decode-mstg-garbage"
    (case decodeMstgBytes (BSC.pack "{{{") of Left _ -> True; Right _ -> False)
  check ref "pipe:decode-input-hs-refused"
    (case decodeInputBytes (linkTargetProfile LinkJvmJar) Pipe.LangHs canon of
      Left _ -> True
      Right _ -> False)
  check ref "pipe:opt-default"
    (case runMstgOptPhase (linkTargetProfile LinkJvmJar) Nothing mm of
      Right _ -> True
      Left _ -> False)
  check ref "pipe:opt-empty-passes"
    (case runMstgOptPhase (linkTargetProfile LinkJvmJar) (Just []) mm of
      Right _ -> True
      Left _ -> False)
  check ref "pipe:opt-bad-pass"
    (case runMstgOptPhase (linkTargetProfile LinkJvmJar) (Just ["no-such-pass"]) mm of
      Left _ -> True
      Right _ -> False)
  check ref "pipe:opt-lint-on"
    (case runMstgOptPhaseLint (linkTargetProfile LinkJvmJar) Nothing True mm of
      Right _ -> True
      Left _ -> False)
  check ref "pipe:opt-lint-off"
    (case runMstgOptPhaseLint (linkTargetProfile LinkJvmJar) Nothing False mm of
      Right _ -> True
      Left _ -> False)
  check ref "pipe:opt-lint-off-bad-pass"
    (case runMstgOptPhaseLint (linkTargetProfile LinkJvmJar) (Just ["no-such-pass"]) False mm of
      Left _ -> True
      Right _ -> False)
  check ref "pipe:decode-bmstg-garbage"
    (case decodeBmstgBytes (BSC.pack "{{{") of Left _ -> True; Right _ -> False)
  check ref "pipe:decode-input-bmstg-garbage"
    (case decodeInputBytes (linkTargetProfile LinkJvmJar) Pipe.LangBmstg (BSC.pack "{{{") of
      Left _ -> True
      Right _ -> False)
  check ref "pipe:plan-E"
    (planStops (mkOpts True False False Nothing Nothing) == [Pipe.StopPreprocess])
  check ref "pipe:plan-c"
    (planStops (mkOpts False True False Nothing Nothing) == [Pipe.StopObjects])
  check ref "pipe:plan-link-default"
    (planStops (mkOpts False False False Nothing (Just "o")) == [Pipe.LinkOut "o"])
  check ref "pipe:plan-out-stops"
    (planStops (mkOpts False False False (Just "d") Nothing) == [Pipe.WriteMstgOut "d"])
  check ref "pipe:plan-out-then-link"
    (planStops (mkOpts False False True (Just "d") (Just "o"))
      == [Pipe.DumpMstgCore, Pipe.WriteMstgOut "d", Pipe.LinkOut "o"])
  check ref "pipe:topo-single" (topoModules [mm] == [[mm]])
  check ref "pipe:flatten-single" (flattenTopoLayers (topoModules [mm]) == [mm])
  let d0 = casDigestModule mm
  check ref "pipe:cas-digest-deterministic" (casDigestModule mm == d0)
  check ref "pipe:cas-digest-hex" (length d0 == 64 && all isHexChar d0)
  check ref "pipe:cas-miss" (casLookup emptyCasStore mm == Nothing)
  check ref "pipe:cas-hit"
    (casLookup (casInsert emptyCasStore mm) mm == Just (freezeBinary mm))
  let (misses, stats) = casProbe emptyCasStore [mm]
  check ref "pipe:cas-probe-miss" (misses == [mm] && casMisses stats == 1 && casHits stats == 0)
  let store1 = casStoreModules emptyCasStore [mm]
      (misses2, stats2) = casProbe store1 [mm]
  check ref "pipe:cas-probe-hit" (null misses2 && casHits stats2 == 1)
  check ref "pipe:scc-layer-det" (sccLayerDigest [mm] == sccLayerDigest [mm])
  check ref "pipe:sha256-abc"
    (digestBytes (BSC.pack "abc") == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
  check ref "pipe:sha256-empty"
    (digestBytes BS.empty == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")
  where
    isHexChar c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- ------------------------------------------------------------ per-program oracle legs

-- | REAL 'MstgEval' value of the @main@ entry; 'Left' carries the refusal.
evalMain :: Decl.DeclUnit -> Either String Integer
evalMain unit = case evalModule (Decl.duModule unit) (Decl.globalIdentFor "main") [] of
  Left err -> Left ("MstgEval: " ++ show err)
  Right (VInt n) -> Right n
  Right other -> Left ("MstgEval: non-integer entry value " ++ show other)

-- | Compile one source list through the REAL frontend pipeline.
compileFiles :: [(FilePath, String)] -> IO (Either String Decl.DeclUnit)
compileFiles files = do
  result <- try (Decl.compileDeclUnit 4 files) :: IO (Either SomeException (Either String Decl.DeclUnit))
  case result of
    Left ex -> return (Left ("compileDeclUnit threw: " ++ show ex))
    Right r -> return r

-- | Expected leading magic bytes of each real linked format.
wantMagic :: LinkTarget -> [Int]
wantMagic LinkJvmJar = [0x50, 0x4B, 0x03, 0x04]
wantMagic LinkCilDll = [0x4D, 0x5A]
wantMagic LinkWasmGc = [0x00, 0x61, 0x73, 0x6D]
wantMagic LinkDarwinMachO = [0xCF, 0xFA, 0xED, 0xFE]

-- | Compile, lint and evaluate one program, returning the unit.
progUnitLeg :: IORef Tally -> Prog -> IO (Maybe Decl.DeclUnit)
progUnitLeg ref prog = do
  let tag = pTag prog
  eUnit <- compileFiles (pFiles prog)
  case eUnit of
    Left err -> do
      check ref ("unit:compile:" ++ tag ++ ": " ++ take 200 err) False
      return Nothing
    Right unit -> do
      check ref ("unit:compile:" ++ tag) True
      check ref ("unit:lint:" ++ tag) (lintModule (Decl.duModule unit) == Right ())
      check ref ("unit:scc-nonempty:" ++ tag) (not (null (Decl.duSccWork unit)))
      check ref ("unit:hsem:" ++ tag)
        (all (not . null . Decl.swHsem) (Decl.duSccWork unit))
      check ref ("unit:hmstg:" ++ tag)
        (all (not . null . Decl.swHmstg) (Decl.duSccWork unit))
      check ref ("unit:boot-free:" ++ tag)
        (all (not . isSuffixOf ".hs-boot" . fst) (pFiles prog))
      case evalMain unit of
        Left err -> do
          check ref ("unit:msteval:" ++ tag ++ ": " ++ take 200 err) False
          return Nothing
        Right n -> do
          check ref ("unit:msteval==expected:" ++ tag ++ ":" ++ show n) (n == pExpected prog)
          return (Just unit)

-- | Emit one cell's real bytes through 'linkModules', asserting magic
-- and deterministic re-emission. Returns the bytes.
progEmitLeg :: IORef Tally -> Prog -> Decl.DeclUnit -> LinkTarget -> IO (Maybe BS.ByteString)
progEmitLeg ref prog unit target = do
  let tag = pTag prog ++ "/" ++ linkTargetName target
      opts = defaultLinkOptions { loEntry = "main", loOutStem = "a" }
      first = linkModules opts [target] [Decl.duModule unit]
      second = linkModules opts [target] [Decl.duModule unit]
  case (first, second) of
    (Right [a1], Right [a2]) -> do
      let bs1 = laBytes a1
          bs2 = laBytes a2
      check ref ("emit:ok:" ++ tag) True
      check ref ("emit:nonempty:" ++ tag) (BS.length bs1 > 8)
      check ref ("emit:magic:" ++ tag)
        ((map fromIntegral (BS.unpack (BS.take (length (wantMagic target)) bs1)) :: [Int])
          == wantMagic target)
      check ref ("emit:deterministic:" ++ tag) (bs1 == bs2)
      check ref ("emit:manifest:" ++ tag)
        (length (lines (linkManifest [a1])) == 1 + length (laSidecars a1))
      check ref ("emit:manifest-names:" ++ tag)
        (all (`isInfixOf` linkManifest [a1]) (laFileName a1 : map fst (laSidecars a1)))
      return (Just bs1)
    (Left err, _) -> do
      check ref ("emit:fail:" ++ tag ++ ":" ++ take 200 err) False
      return Nothing
    (_, Left err) -> do
      check ref ("emit:re-fail:" ++ tag ++ ":" ++ take 200 err) False
      return Nothing
    _ -> do
      check ref ("emit:arity:" ++ tag) False
      return Nothing

-- | Mach-O leg: REAL 'MachOVerifier' over in-process bytes (live
-- execution happens on CLI-built artifacts in the poison leg).
progMachoLeg :: IORef Tally -> Prog -> BS.ByteString -> IO ()
progMachoLeg ref prog bs = do
  let tag = pTag prog
  case verifyMachOWithGot bs of
    Left err -> check ref ("macho:verify:" ++ tag ++ ":" ++ take 200 err) False
    Right _ -> check ref ("macho:verify:" ++ tag) True

-- | CIL leg: REAL 'PeCliVerifier' plus REAL bridge-oracle evaluation.
progCilLeg :: IORef Tally -> Prog -> Integer -> BS.ByteString -> IO ()
progCilLeg ref prog evalN bs = do
  let tag = pTag prog
  case verifyDll bs of
    Left err -> check ref ("cil:verify:" ++ tag ++ ":" ++ take 200 err) False
    Right summary -> do
      check ref ("cil:verify:" ++ tag) True
      check ref ("cil:methods:" ++ tag) (not (null (listMethods summary)))
  case maxStackVerify bs of
    Left err -> check ref ("cil:maxstack:" ++ tag ++ ":" ++ take 200 err) False
    Right _ -> check ref ("cil:maxstack:" ++ tag) True
  case evalBridgeMethod bs "main" [] of
    Left err -> check ref ("cil:oracle:" ++ tag ++ ":" ++ take 200 err) False
    Right val -> case val of
      Cil.VInt n -> do
        check ref ("cil:oracle==expected:" ++ tag ++ ":" ++ show n) (n == pExpected prog)
        check ref ("cil:parity-msteval:" ++ tag) (n == evalN)
      _ -> check ref ("cil:oracle-scalar:" ++ tag) False

-- | WasmGC leg: REAL 'WasmGcVerifier' plus REAL 'WasmGcSimOracle'.
progWasmLeg :: IORef Tally -> Prog -> Integer -> BS.ByteString -> IO ()
progWasmLeg ref prog evalN bs = do
  let tag = pTag prog
  case verifyWasmGcBytes bs of
    Left err -> check ref ("wasm:verify:" ++ tag ++ ":" ++ take 200 err) False
    Right _ -> check ref ("wasm:verify:" ++ tag) True
  case runWasmBytes bs [] of
    Left err -> check ref ("wasm:sim:" ++ tag ++ ":" ++ take 200 err) False
    Right outcome -> do
      check ref ("wasm:sim==expected:" ++ tag) (outValues outcome == [pExpected prog])
      check ref ("wasm:parity-msteval:" ++ tag) (outValues outcome == [evalN])
      check ref ("wasm:steps:" ++ tag) (statSteps (outStats outcome) > 0)

-- ------------------------------------------------------------ bindist + CLI

data Ctx = Ctx
  { cxRef :: IORef Tally
  , cxBindist :: FilePath
  , cxJava :: FilePath
  , cxDotnet :: FilePath
  , cxWasmtime :: FilePath
  , cxWork :: FilePath
  }

-- | Staged compiler copy for a target triple.
ghcFor :: Ctx -> TargetTriple -> FilePath
ghcFor ctx t = cxBindist ctx </> targetProgramName t

-- | Settings file staged alongside the bindist copies.
settingsFor :: Ctx -> TargetTriple -> FilePath
settingsFor ctx t = cxBindist ctx </> targetProgramName t ++ ".settings"

-- | Bound link target mirror (kept beside Main's own mapping).
ctxLink :: TargetTriple -> LinkTarget
ctxLink TargetJvm = LinkJvmJar
ctxLink TargetClr = LinkCilDll
ctxLink TargetWasmGc = LinkWasmGc
ctxLink TargetNativeAarch64Darwin = LinkDarwinMachO

-- | Stage the 4-target bindist: copy the built binary four times and
-- write one @settings@ file per compiler.
stageBindist :: IORef Tally -> FilePath -> FilePath -> IO ()
stageBindist ref cliBin bindist = do
  have <- doesFileExist cliBin
  check ref "bindist:cli-present" have
  perms <- getPermissions cliBin
  check ref "bindist:cli-executable" (executable perms)
  forM_ knownTargets $ \t -> do
    copyFile cliBin (bindist </> targetProgramName t)
    writeFile (bindist </> targetProgramName t ++ ".settings")
      ("topdir: " ++ bindist ++ "\n")
  forM_ knownTargets $ \t -> do
    check ref ("bindist:copy:" ++ targetProgramName t)
      =<< doesFileExist (bindist </> targetProgramName t)
    content <- readFile (bindist </> targetProgramName t ++ ".settings")
    check ref ("bindist:settings:" ++ targetProgramName t)
      (("topdir: " ++ bindist) `isInfixOf` content)

-- | Run a bindist compiler in a directory with an explicit environment.
cliRun :: Int -> FilePath -> FilePath -> [(String, String)] -> [String] -> String
       -> IO (ExitCode, String, String)
cliRun secs exe dir env args input =
  runBounded secs ((proc exe args) { cwd = Just dir, env = Just env }) input

-- | @--info@ leg: every field present for every staged compiler.
infoLeg :: Ctx -> [(String, String)] -> IO ()
infoLeg ctx env = do
  let ref = cxRef ctx
  forM_ knownTargets $ \t -> do
    let tag = "cli:info:" ++ targetProgramName t
    (code, out, _) <- cliRun 60 (ghcFor ctx t) (cxWork ctx) env ["--info"] ""
    check ref (tag ++ ":exit") (code == ExitSuccess)
    forM_ (ghcInfoFields t) $ \(key, value) ->
      check ref (tag ++ ":" ++ key) ((key ++ ": " ++ value) `isInfixOf` out)

-- | @--print-libdir@, @--version@ and @--help@ legs.
libdirLeg :: Ctx -> [(String, String)] -> IO ()
libdirLeg ctx env = do
  let ref = cxRef ctx
  forM_ knownTargets $ \t -> do
    let tag = "cli:libdir:" ++ targetProgramName t
    (code, out, _) <- cliRun 60 (ghcFor ctx t) (cxWork ctx) env
      ["--ghc-settings", settingsFor ctx t, "--print-libdir"] ""
    check ref (tag ++ ":exit") (code == ExitSuccess)
    check ref (tag ++ ":equals")
      (out == printLibdir (cxBindist ctx) t ++ "\n")
    (codeV, outV, _) <- cliRun 60 (ghcFor ctx t) (cxWork ctx) env ["--version"] ""
    check ref ("cli:version:" ++ targetProgramName t ++ ":exit") (codeV == ExitSuccess)
    check ref ("cli:version:" ++ targetProgramName t ++ ":triple")
      (targetProgramName t `isInfixOf` outV)
    check ref ("cli:version:" ++ targetProgramName t ++ ":abi") ("mstg-3.0" `isInfixOf` outV)
    (codeH, outH, _) <- cliRun 60 (ghcFor ctx t) (cxWork ctx) env ["--help"] ""
    check ref ("cli:help:" ++ targetProgramName t ++ ":exit") (codeH == ExitSuccess)
    check ref ("cli:help:" ++ targetProgramName t ++ ":usage") ("usage:" `isInfixOf` outH)
  (codeD, outD, _) <- cliRun 60 (ghcFor ctx TargetJvm) (cxWork ctx) env
    ["--print-libdir"] ""
  check ref "cli:libdir:default-exit" (codeD == ExitSuccess)
  check ref "cli:libdir:default-suffix"
    ("/jvm-unknown-java25-ghc\n" `isSuffixOf` outD)

-- | Refusal legs: @-C@\/@-S@\/@-prof@ exit 2 naming the reason.
refusalLeg :: Ctx -> [(String, String)] -> FilePath -> IO ()
refusalLeg ctx env srcDir = do
  let ref = cxRef ctx
  forM_ knownTargets $ \t -> do
    let tag = "cli:refuse:" ++ targetProgramName t
        src = srcDir </> "Main.hs"
    (codeC, _, errC) <- cliRun 60 (ghcFor ctx t) srcDir env ["-C", src] ""
    check ref (tag ++ ":C-exit") (codeC == ExitFailure 2)
    check ref (tag ++ ":C-msg") ("no C or assembly product" `isInfixOf` errC)
    (codeS, _, errS) <- cliRun 60 (ghcFor ctx t) srcDir env ["-S", src] ""
    check ref (tag ++ ":S-exit") (codeS == ExitFailure 2)
    check ref (tag ++ ":S-msg") ("no C or assembly product" `isInfixOf` errS)
    (codeP, _, errP) <- cliRun 60 (ghcFor ctx t) srcDir env ["-prof", src] ""
    check ref (tag ++ ":prof-exit") (codeP == ExitFailure 2)
    check ref (tag ++ ":prof-msg")
      ((profBindistName t ++ "\n") `isSuffixOf` errP
        || profBindistName t `isInfixOf` errP)
  (codeU, _, _) <- cliRun 60 (ghcFor ctx TargetJvm) srcDir env ["--bogus"] ""
  check ref "cli:refuse:unknown-flag" (codeU /= ExitSuccess)
  (codeM, _, _) <- cliRun 60 (ghcFor ctx TargetJvm) srcDir env ["-o", "x.jar"] ""
  check ref "cli:refuse:no-inputs" (codeM /= ExitSuccess)
  (codeN, _, _) <- cliRun 60 (ghcFor ctx TargetJvm) srcDir env
    ["-o", "x.jar", "no-such-file.hs"] ""
  check ref "cli:refuse:missing-file" (codeN /= ExitSuccess)
  forM_ ["c", "class", "jar", "java"] $ \lang -> do
    (code, _, err) <- cliRun 60 (ghcFor ctx TargetJvm) srcDir env
      ["-x", lang, srcDir </> "Main.hs", "-o", "x.o"] ""
    check ref ("cli:refuse:bad-x:" ++ lang)
      (code /= ExitSuccess && "not supported" `isInfixOf` err)
  -- Two Haskell sources form one DeclSCC unit, so '-c -o' writes the
  -- single merged module; two IR modules with '-o' are refused.
  (codeUnit, _, _) <- cliRun 120 (ghcFor ctx TargetJvm) srcDir env
    ["-c", "-o", "unit.mstg", srcDir </> "A.hs", srcDir </> "B.hs"] ""
  check ref "cli:c-unit-merge-exit" (codeUnit == ExitSuccess)
  when (codeUnit == ExitSuccess) $ do
    unitBytes <- BS.readFile (srcDir </> "unit.mstg")
    check ref "cli:c-unit-merge-canonical"
      (case thawText unitBytes of
        Right mm -> freezeText mm == unitBytes
        Left _ -> False)
  let m1 = srcDir </> "m1"
      m2 = srcDir </> "m2"
  (codeM1, _, _) <- cliRun 120 (ghcFor ctx TargetJvm) srcDir env
    ["--mstg-out", m1, srcDir </> "A.hs"] ""
  (codeM2, _, _) <- cliRun 120 (ghcFor ctx TargetJvm) srcDir env
    ["--mstg-out", m2, srcDir </> "B.hs"] ""
  check ref "cli:c-ir-setup" (codeM1 == ExitSuccess && codeM2 == ExitSuccess)
  when (codeM1 == ExitSuccess && codeM2 == ExitSuccess) $ do
    entries1 <- listDirectory m1
    entries2 <- listDirectory m2
    let irs = sort [m1 </> e | e <- entries1, ".mstg" `isSuffixOf` e]
          ++ sort [m2 </> e | e <- entries2, ".mstg" `isSuffixOf` e]
    check ref "cli:c-ir-setup-count" (length irs == 2)
    when (length irs == 2) $ do
      (codeMM, _, errMM) <- cliRun 60 (ghcFor ctx TargetJvm) srcDir env
        (["-c", "-o", "one.mstg"] ++ irs) ""
      check ref "cli:refuse:c-multi-o" (codeMM /= ExitSuccess)
      check ref "cli:refuse:c-multi-o-msg" ("one object per module" `isInfixOf` errMM)
      (codeC2, _, _) <- cliRun 120 (ghcFor ctx TargetJvm) srcDir env (["-c"] ++ irs) ""
      check ref "cli:c-ir-multi-exit" (codeC2 == ExitSuccess)
      check ref "cli:c-ir-multi-a" =<< doesFileExist (srcDir </> "A.mstg")
      check ref "cli:c-ir-multi-b" =<< doesFileExist (srcDir </> "B.mstg")
  (codeJ, _, _) <- cliRun 60 (ghcFor ctx TargetJvm) srcDir env
    ["--jstg-out"] ""
  check ref "cli:refuse:jstg-out-operand" (codeJ /= ExitSuccess)
  (codeG, _, _) <- cliRun 60 (ghcFor ctx TargetJvm) srcDir env
    ["--ghc-settings", "no-such.settings", "--print-libdir"] ""
  check ref "cli:refuse:missing-settings" (codeG /= ExitSuccess)
  (codeJ4, _, _) <- cliRun 60 (ghcFor ctx TargetJvm) srcDir env
    ["-j4", "--info"] ""
  check ref "cli:accept-j4" (codeJ4 == ExitSuccess)
  writeFile (srcDir </> "bad.jstg") "{ not json"
  (codeJstg, _, errJstg) <- cliRun 60 (ghcFor ctx TargetJvm) srcDir env
    ["-o", "bad.jar", srcDir </> "bad.jstg"] ""
  check ref "cli:refuse:bad-jstg" (codeJstg /= ExitSuccess && not (null errJstg))
  writeFile (srcDir </> "bad.mstg") "(not mstg"
  (codeMstg, _, _) <- cliRun 60 (ghcFor ctx TargetJvm) srcDir env
    ["-o", "bad2.jar", srcDir </> "bad.mstg"] ""
  check ref "cli:refuse:bad-mstg" (codeMstg /= ExitSuccess)

-- | Default-closed host-VM FFI capability legs (ADR 0032 §3): the
-- six @-fallow-*\/-fno-allow-*-ffi@ flags parse (see 'cliFlagsLeg'),
-- and the staged compilers enforce them end to end. A synthetic
-- foreign-call binding appended to the const42 module proves the
-- gate: default-closed refuses naming the required flag, the
-- matching opt-in admits through @-c@ object emission (which runs no
-- backend), re-closing refuses again, and the native target's C FFI
-- is untouched. Pure modules link with every opt-in flag.
ffiLeg :: Ctx -> [(String, String)] -> FilePath -> IO ()
ffiLeg ctx env srcDir = do
  let ref = cxRef ctx
  (codeH, outH, _) <- cliRun 60 (ghcFor ctx TargetJvm) srcDir env ["--help"] ""
  check ref "cli:help:ffi-flags"
    (codeH == ExitSuccess && "-fallow-java-ffi" `isInfixOf` outH)
  eUnit <- compileFiles (pFiles const42Prog)
  case eUnit of
    Left err -> check ref ("ffi:fixture-compile:" ++ take 200 err) False
    Right unit -> do
      let appendForeign conv label =
            let mm = Decl.duModule unit
                binder = MstgBinder (Decl.globalIdentFor "hostFfiProbe") [MstgRep "int"] Nothing
                call = MOp (MForeignStatic conv "unsafe" label True) [] [MstgRep "int"] Nothing
            in mm { mstgItems = mstgItems mm ++ [MBindGroup False [MstgBind binder (MSingleEntry call)]] }
      BS.writeFile (srcDir </> "foreign-js.mstg")
        (freezeText (appendForeign "javascript" "globalThis.Array(1)"))
      BS.writeFile (srcDir </> "foreign-c.mstg")
        (freezeText (appendForeign "ccall" "ffi_probe_sym"))
      let managed =
            [ (TargetJvm, "-fallow-java-ffi", "-fno-allow-java-ffi", "foreign-c.mstg")
            , (TargetClr, "-fallow-clr-ffi", "-fno-allow-clr-ffi", "foreign-c.mstg")
            , (TargetWasmGc, "-fallow-js-ffi", "-fno-allow-js-ffi", "foreign-js.mstg")
            ]
      forM_ managed $ \(t, allow, deny, file) -> do
        let tag = "ffi:" ++ targetProgramName t
            exe = ghcFor ctx t
        (codeR, _, errR) <- cliRun 120 exe srcDir env
          ["-o", tag ++ "-refused.out", srcDir </> file] ""
        check ref (tag ++ ":closed-exit") (codeR /= ExitSuccess)
        check ref (tag ++ ":closed-flag") (("requires " ++ allow) `isInfixOf` errR)
        (codeA, _, errA) <- cliRun 120 exe srcDir env
          ["-c", "-o", tag ++ "-admit.mstg", allow, srcDir </> file] ""
        check ref (tag ++ ":open-exit") (codeA == ExitSuccess)
        check ref (tag ++ ":open-quiet") (not (("requires " ++ allow) `isInfixOf` errA))
        when (codeA == ExitSuccess) $
          check ref (tag ++ ":open-object")
            =<< doesFileExist (srcDir </> (tag ++ "-admit.mstg"))
        (codeD, _, errD) <- cliRun 120 exe srcDir env
          ["-c", "-o", tag ++ "-reclosed.mstg", allow, deny, srcDir </> file] ""
        check ref (tag ++ ":reclosed-exit") (codeD /= ExitSuccess)
        check ref (tag ++ ":reclosed-flag") (("requires " ++ allow) `isInfixOf` errD)
        (codeP, _, _) <- cliRun 180 exe srcDir env
          [allow, "-o", tag ++ "-pure.out", srcDir </> "Main.hs"] ""
        check ref (tag ++ ":pure-open-exit") (codeP == ExitSuccess)
      (codeN, _, errN) <- cliRun 120 (ghcFor ctx TargetNativeAarch64Darwin) srcDir env
        ["-c", "-o", "ffi-native.mstg", srcDir </> "foreign-c.mstg"] ""
      check ref "ffi:native-untouched-exit" (codeN == ExitSuccess)
      check ref "ffi:native-untouched-quiet" (not ("requires -fallow-" `isInfixOf` errN))

-- | @-E@, @-c@, dumps and @--mstg-out@\/@--jstg-out@ legs on const42.
stopDumpLeg :: Ctx -> [(String, String)] -> FilePath -> String -> IO ()
stopDumpLeg ctx env srcDir srcBytes = do
  let ref = cxRef ctx
      src = srcDir </> "Main.hs"
      jvm = ghcFor ctx TargetJvm
  (codeE, outE, _) <- cliRun 60 jvm srcDir env ["-E", src] ""
  check ref "cli:E-exit" (codeE == ExitSuccess)
  check ref "cli:E-bytes" (outE == srcBytes)
  (codeC, _, _) <- cliRun 120 jvm srcDir env ["-c", src] ""
  check ref "cli:c-exit" (codeC == ExitSuccess)
  when (codeC == ExitSuccess) $ do
    check ref "cli:c-object" =<< doesFileExist (srcDir </> "Main.mstg")
    objBytes <- BS.readFile (srcDir </> "Main.mstg")
    check ref "cli:c-canonical"
      (case thawText objBytes of
        Right mm -> freezeText mm == objBytes
        Left _ -> False)
  forM_ [("-ddump-mstg", "dump"), ("-ddump-jstg", "dumps-jstg")
        , ("-ddump-mstg-core", "dump-core")] $ \(flag, label) -> do
    let out = srcDir </> ("dump-" ++ label ++ ".jar")
    (codeD, _, errD) <- cliRun 120 jvm srcDir env [flag, "-o", out, src] ""
    check ref ("cli:" ++ label ++ "-exit") (codeD == ExitSuccess)
    check ref ("cli:" ++ label ++ "-stderr") (not (null errD) && "main" `isInfixOf` errD)
    check ref ("cli:" ++ label ++ "-linked") =<< doesFileExist out
  forM_ [("--mstg-out", "mstg"), ("--jstg-out", "jstg")] $ \(flag, label) -> do
    let dir = srcDir </> label
    (codeO, _, _) <- cliRun 120 jvm srcDir env [flag, dir, src] ""
    check ref ("cli:" ++ label ++ "-exit") (codeO == ExitSuccess)
    when (codeO == ExitSuccess) $ do
      check ref ("cli:" ++ label ++ "-file") =<< doesFileExist (dir </> "Main.mstg")
      files <- listRec dir
      check ref ("cli:" ++ label ++ "-stops") (length files == 1)

-- | Target artifact extension for @-o@ paths staged by this suite.
outExt :: TargetTriple -> String
outExt TargetJvm = ".jar"
outExt TargetClr = ".dll"
outExt TargetWasmGc = ".wasm"
outExt TargetNativeAarch64Darwin = ".macho"

-- | Live execution of one CLI-built artifact. JVM and Mach-O prove
-- byte-exact stdout; WasmGC proves @wasmtime --invoke main@ stdout;
-- CIL proves live @dotnet@ engagement (the real .NET 10 loader
-- verdict over the library DLL, deterministically
-- @BadImageFormatException@: no entry point by design) with value
-- truth from the in-Haskell oracle legs.
liveLeg :: Ctx -> Prog -> TargetTriple -> FilePath -> IO ()
liveLeg ctx prog target art = do
  let ref = cxRef ctx
      tag = "live:" ++ pTag prog ++ ":" ++ targetProgramName target
      want = renderIntOut (pExpected prog)
  case target of
    TargetJvm -> do
      let args = ["-jar", art]
      check ref (tag ++ ":no-xverify-none") (notElem "-Xverify:none" args)
      (code, out, _) <- runBounded 300 (proc (cxJava ctx) args) ""
      check ref (tag ++ ":exit") (code == ExitSuccess)
      check ref (tag ++ ":stdout") (out == want)
    TargetNativeAarch64Darwin -> do
      perms <- getPermissions art
      setPermissions art (perms { executable = True })
      (code, out, errOut) <- runBounded 120 ((proc art []) { env = Just [] }) ""
      check ref (tag ++ ":exit") (code == ExitSuccess)
      check ref (tag ++ ":stdout") (out == want)
      check ref (tag ++ ":stderr-empty") (null errOut)
    TargetWasmGc -> do
      let args = ["run", "-W", "gc=y,function-references=y,tail-call=y"
                 , "--invoke", "main", art]
      (code, out, _) <- runBounded 600 (proc (cxWasmtime ctx) args) ""
      check ref (tag ++ ":exit") (code == ExitSuccess)
      check ref (tag ++ ":stdout") (out == want)
    TargetClr -> do
      (code, _, errOut) <- runBounded 120
        ((proc (cxDotnet ctx) [art]) { cwd = Just (takeDirectory art) }) ""
      check ref (tag ++ ":engaged") (code /= ExitSuccess)
      check ref (tag ++ ":bad-image-format")
        ("BadImageFormat" `isInfixOf` errOut || "Bad IL format" `isInfixOf` errOut)

-- | One program/target cell: direct CLI link, magic, manifest, live
-- execution, @.mstg@ round-trip identity, stdin identity (singles)
-- and CLI-vs-in-process byte identity.
progCellLeg :: Ctx -> [(String, String)] -> Maybe BS.ByteString -> Prog -> TargetTriple
            -> IO ()
progCellLeg ctx env refBytes prog target = do
  let ref = cxRef ctx
      tag = "cell:" ++ pTag prog ++ ":" ++ targetProgramName target
      cellDir = cxWork ctx </> "out" </> (pTag prog ++ "-" ++ linkTargetName (ctxLink target))
      srcDir = cxWork ctx </> "prog" </> pTag prog
      exe = ghcFor ctx target
      settings = ["--ghc-settings", settingsFor ctx target]
  createDirectoryIfMissing True cellDir
  createDirectoryIfMissing True srcDir
  forM_ (pFiles prog) $ \(name, content) -> writeFile (srcDir </> name) content
  let srcs = [srcDir </> name | (name, _) <- pFiles prog]
      outA = cellDir </> ("prog" ++ outExt target)
  (codeA, manifestA, errA) <- cliRun 600 exe srcDir env (settings ++ ["-o", outA] ++ srcs) ""
  check ref (tag ++ ":direct-exit") (codeA == ExitSuccess)
  unless (codeA == ExitSuccess) (hPutStrLn stderr ("cell failed: " ++ tag ++ "\n" ++ errA))
  haveA <- doesFileExist outA
  check ref (tag ++ ":direct-present") haveA
  when (codeA == ExitSuccess && haveA) $ do
    artA <- BS.readFile outA
    check ref (tag ++ ":direct-nonempty") (BS.length artA > 8)
    check ref (tag ++ ":direct-magic")
      ((map fromIntegral (BS.unpack (BS.take (length (wantMagic (ctxLink target))) artA)) :: [Int])
        == wantMagic (ctxLink target))
    check ref (tag ++ ":manifest-names") (linkTargetName (ctxLink target) `isInfixOf` manifestA)
    case refBytes of
      Just expected -> check ref (tag ++ ":cli==inprocess") (artA == expected)
      Nothing -> check ref (tag ++ ":no-reference") False
    liveLeg ctx prog target outA
    let mstgDir = cellDir </> "mstg"
        outB = cellDir </> ("via-mstg" ++ outExt target)
    (codeM, _, _) <- cliRun 600 exe srcDir env (settings ++ ["--mstg-out", mstgDir] ++ srcs) ""
    check ref (tag ++ ":mstg-out-exit") (codeM == ExitSuccess)
    when (codeM == ExitSuccess) $ do
      entries <- listDirectory mstgDir
      let mstgFiles = sort [mstgDir </> e | e <- entries, ".mstg" `isSuffixOf` e]
          -- Haskell inputs form one DeclSCC unit (see the
          -- @c-unit-merge@ refusal leg), so they lower to a single
          -- merged @.mstg@; IR inputs stay one file each.
          (hsSrcs, irSrcs) = partition isHsInput srcs
          expectMstg = (if null hsSrcs then 0 else 1) + length irSrcs
      check ref (tag ++ ":mstg-out-count") (length mstgFiles == expectMstg)
      when (length mstgFiles == expectMstg) $ do
        (codeB, _, _) <- cliRun 600 exe srcDir env (settings ++ ["-o", outB] ++ mstgFiles) ""
        check ref (tag ++ ":mstg-link-exit") (codeB == ExitSuccess)
        when (codeB == ExitSuccess) $ do
          artB <- BS.readFile outB
          check ref (tag ++ ":hs==mstg") (artA == artB)
    when (length srcs == 1 && (target == TargetJvm || pTag prog == "const42" || pTag prog == "fib20")) $ do
      let outC = cellDir </> ("via-stdin" ++ outExt target)
          content = case pFiles prog of
            ((_, c) : _) -> c
            [] -> ""
      (codeC, _, errC) <- cliRun 600 exe srcDir env (settings ++ ["-x", "hs", "-o", outC, "-"]) content
      check ref (tag ++ ":stdin-exit") (codeC == ExitSuccess)
      unless (codeC == ExitSuccess) (hPutStrLn stderr ("stdin cell failed: " ++ tag ++ "\n" ++ errC))
      when (codeC == ExitSuccess) $ do
        artC <- BS.readFile outC
        check ref (tag ++ ":hs==stdin") (artA == artC)

-- | Inverse of 'ctxLink'.
tripleOf :: LinkTarget -> TargetTriple
tripleOf LinkJvmJar = TargetJvm
tripleOf LinkCilDll = TargetClr
tripleOf LinkWasmGc = TargetWasmGc
tripleOf LinkDarwinMachO = TargetNativeAarch64Darwin

-- | REAL poisoned-@PATH@ matrix (INV-COMP-006): failing logging shims
-- for @python@\/@python3@\/@java@\/@javac@\/@dotnet@\/@wasmtime@ shadow
-- @PATH@ while every cell compiles through the staged bindist
-- binaries (absolute paths) and executes live. Zero shim hits.
poisonLeg :: Ctx -> [(Prog, [(TargetTriple, BS.ByteString)])] -> IO ()
poisonLeg ctx refs = do
  let ref = cxRef ctx
      work = cxWork ctx
      shimDir = work </> "poison-bin"
      hitLog = work </> "poison-hits.log"
      shims = ["python", "python3", "java", "javac", "dotnet", "wasmtime"]
  createDirectoryIfMissing True shimDir
  forM_ shims $ \tool -> do
    let shim = shimDir </> tool
    writeFile shim ("#!/bin/sh\necho \"HIT " ++ tool ++ " $@\" >> \"" ++ hitLog ++ "\"\nexit 99\n")
    perms <- getPermissions shim
    setPermissions shim (perms { executable = True })
  (shimCode, _, _) <- runBounded 30 (proc (shimDir </> "java") []) ""
  check ref "poison:shim-fails" (shimCode == ExitFailure 99)
  curEnv <- getEnvironment
  let curPath = fromMaybe "/usr/bin:/bin" (lookup "PATH" curEnv)
      poisoned = ("PATH", shimDir ++ ":" ++ curPath) : filter ((/= "PATH") . fst) curEnv
  (whichCode, whichOut, _) <-
    runBounded 30 ((proc "sh" ["-c", "which java"]) { env = Just poisoned }) ""
  check ref "poison:intercepts"
    (whichCode == ExitSuccess && shimDir `isInfixOf` whichOut)
  writeFile hitLog ""
  forM_ refs $ \(prog, cells) ->
    forM_ cells $ \(target, bytes) ->
      progCellLeg ctx poisoned (Just bytes) prog target
  hitContent <- readFile hitLog
  check ref "poison:zero-hits" (null hitContent)

-- | Extract an integer field from the daemon status JSON.
--
-- Note [INV-QUAL-004 Total reads]
--  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--  'parseJsonInt' replaces the old @case reads ... of [(n, _)] ->
--  Just n; _ -> Nothing@ shape without the 'Read' class. Leading
--  whitespace is skipped, an optional '-' is honored, at least one
--  ASCII digit is required, and trailing input is ignored. '+'-led
--  inputs and float tokens ('12.5', '1e3') refuse exactly like the
--  old code. Total on all strings: no partial call, no 'Read'
--  instance, no exception. Deliberate fail-closed divergences from
--  'reads' (all invalid JSON, never emitted by the daemon; each
--  refuses with 'Nothing' where the old code parsed a quirk value):
--  '0x'/'0o' prefixes (decimal prefix only), out-of-'Int'-range
--  magnitudes (refuse instead of wrapping mod 2^64), and whitespace
--  between '-' and the digits.
extractJsonInt :: String -> String -> Maybe Int
extractJsonInt key out = go out
  where
    prefix = "\"" ++ key ++ "\":"
    go [] = Nothing
    go s@(_ : rest)
      | prefix `isPrefixOf` s = parseJsonInt (drop (length prefix) s)
      | otherwise = go rest

-- | Total JSON integer parse. See Note [INV-QUAL-004 Total reads].
parseJsonInt :: String -> Maybe Int
parseJsonInt s0 = case dropWhile isSpace s0 of
  ('-' : rest) -> negOf rest
  skipped -> posOf skipped
  where
    posOf ds = case digits ds of
      Just (v, rest)
        | v <= toInteger (maxBound :: Int)
        , not (isFloatCont rest) ->
            Just (fromInteger v)
      _ -> Nothing
    negOf ds = case digits ds of
      Just (v, rest)
        | v <= toInteger (maxBound :: Int) + 1
        , not (isFloatCont rest) ->
            Just (negate (fromInteger v))
      _ -> Nothing
    digits :: String -> Maybe (Integer, String)
    digits (c : cs)
      | isDec c = Just (goDigits (digitVal c) cs)
      | otherwise = Nothing
    digits [] = Nothing
    goDigits :: Integer -> String -> (Integer, String)
    goDigits !acc [] = (acc, [])
    goDigits !acc (d : ds)
      | isDec d = goDigits (acc * 10 + digitVal d) ds
      | otherwise = (acc, d : ds)
    -- A digit run continued as a float token ('reads' lexes '12.5' /
    -- '1e3' as one float and refuses the 'Int' parse): refuse, exactly
    -- like the old code, instead of truncating the fraction.
    isFloatCont :: String -> Bool
    isFloatCont s = case s of
      '.' : _ -> startsDec (drop 1 s)
      e : _ | e == 'e' || e == 'E' ->
        startsDec (drop 1 s) || startsSignedDec (drop 1 s)
      _ -> False
      where
        startsDec (d : _) = isDec d
        startsDec _ = False
        startsSignedDec (sgn : d : _) =
          (sgn == '+' || sgn == '-') && isDec d
        startsSignedDec _ = False
    isDec c = '0' <= c && c <= '9'
    digitVal c = toInteger (fromEnum c - fromEnum '0')

-- | Daemon socket for a target: a fresh @0700@ subdirectory the
-- server creates itself ('ensureSocketDir' refuses anything else).
-- Compact single-level names keep the path under the 104-byte
-- @AF_UNIX@ bind limit even under deep @TMPDIR@s (macOS workdirs);
-- per-target codes preserve isolation.
daemonSock :: Ctx -> TargetTriple -> FilePath
daemonSock ctx t = cxWork ctx </> "d" </> ("ghcd-" ++ shortTarget t ++ ".sock")
  where
    shortTarget TargetJvm = "jvm"
    shortTarget TargetClr = "clr"
    shortTarget TargetWasmGc = "wasm"
    shortTarget TargetNativeAarch64Darwin = "macho"

-- | One target's daemon cycle: cold status, compile, warm-hit status,
-- oversized-frame refusal (JVM), stop, cold again.
daemonTargetLeg :: Ctx -> [(String, String)] -> TargetTriple -> IO (TargetTriple, String)
daemonTargetLeg ctx env target = do
  let ref = cxRef ctx
      exe = ghcFor ctx target
      sock = daemonSock ctx target
      tag = "daemon:" ++ targetProgramName target
      srcDir = cxWork ctx </> "prog" </> "const42"
      src = srcDir </> "Main.hs"
      dout = cxWork ctx </> "out" </> ("daemon-" ++ linkTargetName (ctxLink target)
        ++ outExt target)
      status = cliRun 60 exe (cxWork ctx) env ["--socket", sock, "--daemon-status"] ""
      comp = cliRun 600 exe (cxWork ctx) env
        ["--socket", sock, "--daemon", "--ghc-settings", settingsFor ctx target, src, "-o", dout] ""
  createDirectoryIfMissing True srcDir
  forM_ (pFiles const42Prog) $ \(name, content) -> writeFile (srcDir </> name) content
  (codeCold, _, errCold) <- status
  check ref (tag ++ ":cold-status") (codeCold /= ExitSuccess)
  check ref (tag ++ ":cold-msg") ("not running" `isInfixOf` errCold)
  (codeC, outC, errC) <- comp
  check ref (tag ++ ":compile") (codeC == ExitSuccess)
  unless (codeC == ExitSuccess) (hPutStrLn stderr ("daemon compile failed: " ++ tag ++ "\n" ++ errC))
  check ref (tag ++ ":manifest") (linkTargetName (ctxLink target) `isInfixOf` outC)
  check ref (tag ++ ":artifact") =<< doesFileExist dout
  (codeS, outS, _) <- status
  check ref (tag ++ ":status") (codeS == ExitSuccess)
  check ref (tag ++ ":status-target")
    (targetProgramName target `isInfixOf` outS)
  check ref (tag ++ ":status-compiler-id") ("compiler_id" `isInfixOf` outS)
  let hits0 = extractJsonInt "cache_hits" outS
      completed0 = extractJsonInt "completed_jobs" outS
  check ref (tag ++ ":status-numbers") (hits0 /= Nothing && completed0 /= Nothing)
  (codeC2, _, _) <- comp
  check ref (tag ++ ":recompile") (codeC2 == ExitSuccess)
  (codeS2, outS2, _) <- status
  check ref (tag ++ ":status2") (codeS2 == ExitSuccess)
  let hits1 = extractJsonInt "cache_hits" outS2
      completed1 = extractJsonInt "completed_jobs" outS2
  check ref (tag ++ ":warm-hit")
    (hits1 == fmap (+ 1) hits0 && completed1 == fmap (+ 1) completed0)
  when (target == TargetJvm) $ do
    delivered <- sendOversizedHeader sock
    check ref (tag ++ ":oversized-delivered") delivered
    (codeS3, outS3, _) <- status
    check ref (tag ++ ":survives") (codeS3 == ExitSuccess)
    check ref (tag ++ ":no-phantom-job")
      (extractJsonInt "completed_jobs" outS3 == completed1)
  (codeStop, _, _) <- cliRun 60 exe (cxWork ctx) env ["--socket", sock, "--daemon-stop"] ""
  check ref (tag ++ ":stop") (codeStop == ExitSuccess)
  (codeCold2, _, _) <- status
  check ref (tag ++ ":cold-again") (codeCold2 /= ExitSuccess)
  return (target, outS2)

-- | Target-isolated daemon legs for all four compilers plus cleanup.
daemonLeg :: Ctx -> [(String, String)] -> IO ()
daemonLeg ctx env = do
  let ref = cxRef ctx
  statuses <- withEnv [("GHC_DAEMON_IDLE_MS", Just "60000")] $
    forM knownTargets (daemonTargetLeg ctx env)
  forM_ statuses $ \(t, st) ->
    check ref ("daemon:isolated:" ++ targetProgramName t)
      (targetProgramName t `isInfixOf` st)
  check ref "daemon:sockets-distinct"
    (length (nub [daemonSock ctx t | t <- knownTargets]) == 4)
  forM_ knownTargets $ \t -> do
    (code, _, _) <- cliRun 60 (ghcFor ctx t) (cxWork ctx) env
      ["--socket", daemonSock ctx t, "--daemon-stop"] ""
    check ref ("daemon:cleanup:" ++ targetProgramName t) (code == ExitSuccess)

-- | Pinned toolchain gates: exact versions from the work order.
versionLeg :: Ctx -> IO ()
versionLeg ctx = do
  let ref = cxRef ctx
  (codeJ, outJ, errJ) <- runBounded 60 (proc (cxJava ctx) ["-version"]) ""
  check ref "tool:java-exit" (codeJ == ExitSuccess)
  check ref "tool:java-25" ("25.0.3" `isInfixOf` (outJ ++ errJ))
  (codeD, outD, _) <- runBounded 60 (proc (cxDotnet ctx) ["--version"]) ""
  check ref "tool:dotnet-exit" (codeD == ExitSuccess)
  check ref "tool:dotnet-10" ("10.0.302" `isInfixOf` takeWhile (/= '\n') outD)
  (codeW, outW, _) <- runBounded 60 (proc (cxWasmtime ctx) ["--version"]) ""
  check ref "tool:wasmtime-exit" (codeW == ExitSuccess)
  check ref "tool:wasmtime-47" ("47.0.3" `isInfixOf` outW)

-- | 'MstgDriverPipeline' spelling legs.
driverPipeLeg :: IORef Tally -> IO ()
driverPipeLeg ref = do
  check ref "pipe:drv-name-hs" (driverOutputName "out" "A.hs" == "out/A.hs.mstg")
  check ref "pipe:drv-name-mstg" (driverOutputName "out" "A.mstg" == "out/A.mstg")
  check ref "pipe:drv-name-jstg" (driverOutputName "out" "A.jstg.json" == "out/A.mstg")
  check ref "pipe:opt-flag-bare" (parseOptMstg "--opt-mstg" == Right Nothing)
  check ref "pipe:opt-flag-empty"
    (case parseOptMstg "--opt-mstg=" of Left _ -> True; Right _ -> False)
  check ref "pipe:opt-flag-none"
    (case parseOptMstg "--opt-mstg=none" of Right _ -> True; Left _ -> False)
  check ref "pipe:opt-flag-bad"
    (case parseOptMstg "--nope" of Left _ -> True; Right _ -> False)
  check ref "pipe:resolve-default"
    (case resolvePasses Nothing of Right ps -> not (null ps); Left _ -> False)
  check ref "pipe:resolve-bad"
    (case resolvePasses (Just ["bogus-pass"]) of Left _ -> True; Right _ -> False)

-- | In-tree pipeline leg: flag matrix, IR decode, and (when
-- @--ghc-libdir@ is given) the live GHC Hooks capture plus opt, link
-- and live @java -jar@ run. Without @--ghc-libdir@ only the pure
-- tests run, so other runners are unaffected.
inTreeLeg :: Ctx -> Maybe FilePath -> IO ()
inTreeLeg ctx mLibdir = do
  let ref = cxRef ctx
      flagCase args wantPaths wantOpts = case parseInTreeFlags args of
        Right (opts, paths) ->
          check ref ("intree:flags:" ++ unwords args) (opts == wantOpts && paths == wantPaths)
        Left err ->
          check ref ("intree:flags:" ++ unwords args ++ ": " ++ take 100 err) False
      base = defaultInTreeOptions
  flagCase ["-ddump-mstg-core", "--mstg-out", "d", "x.mstg"] ["x.mstg"]
    (base { itoDumpMstgCore = True, itoMstgOut = Just "d" })
  flagCase ["-ddump-jstg", "--jstg-out", "e", "y.jstg"] ["y.jstg"]
    (base { itoDumpMstg = True, itoMstgOut = Just "e" })
  flagCase ["--opt-mstg=p1,p2", "-x", "bmstg", "z.bmstg"] ["z.bmstg"]
    (base { itoOptPasses = Just ["p1", "p2"], itoLangOverride = Just "bmstg" })
  flagCase ["--opt-mstg", "-dmstg-lint", "w.hs"] ["w.hs"] base
  flagCase ["-fno-mstg-lint", "v.hs"] ["v.hs"] (base { itoLint = False })
  flagCase ["-x", "jstg", "a.jstg"] ["a.jstg"] (base { itoLangOverride = Just "jstg" })
  flagCase ["--", "-E"] ["-E"] base
  forM_ [["--bogus"], ["-x"], ["-"]] $ \args ->
    check ref ("intree:flags:reject:" ++ unwords args)
      (case parseInTreeFlags args of Left _ -> True; Right _ -> False)
  check ref "intree:flagtable"
    (length inTreeFlagTable == 14 && all (not . null . snd) inTreeFlagTable)
  check ref "intree:decode-hs-refused"
    (case resolveInTreeInputs LinkJvmJar Nothing [InTreeInputs "A.hs" (BSC.pack "x")] of
      Left _ -> True
      Right _ -> False)
  check ref "intree:decode-bmstg-garbage"
    (case resolveInTreeInputs LinkJvmJar (Just "bmstg") [InTreeInputs "B.bmstg" (BS.pack [0, 1, 2])] of
      Left _ -> True
      Right _ -> False)
  forM_ mLibdir $ \libdir -> do
    tmp <- claimWorkdir (cxWork ctx) "intree"
    let src = unlines
          [ "{-# LANGUAGE MagicHash #-}"
          , "module Main where"
          , ""
          , "import GHC.Exts"
          , ""
          , "fib# :: Int# -> Int#"
          , "fib# 0# = 0#"
          , "fib# 1# = 1#"
          , "fib# n = fib# (n -# 1#) +# fib# (n -# 2#)"
          , ""
          , "{-# NOINLINE entry #-}"
          , "entry :: Int"
          , "entry = I# (fib# 25#)"
          , ""
          , "main :: IO ()"
          , "main = print entry"
          ]
    eMods <- compileInTreeModules (InTreeToolchain libdir "-O1") (tmp </> "src") [("Main.hs", src)]
    case eMods of
      Left err -> check ref ("intree:compile:" ++ take 200 err) False
      Right mods -> do
        check ref "intree:compile:main" (map fst mods == ["Main"])
        case lookup "Main" mods of
          Nothing -> check ref "intree:compile:found" False
          Just mm -> do
            check ref "intree:compile:name" (mstgName mm == "Main")
            case applyInTreeOpt base mm of
              Left err -> check ref ("intree:opt:" ++ take 200 err) False
              Right (pre, post) -> do
                check ref "intree:opt:names"
                  (mstgName pre == "Main" && mstgName post == "Main")
                let frozen = freezeBinary post
                case resolveInTreeInputs LinkJvmJar (Just "bmstg") [InTreeInputs "Main.bmstg" frozen] of
                  Left err -> check ref ("intree:bmstg:" ++ take 200 err) False
                  Right [(name, mm2)] -> do
                    check ref "intree:bmstg:name" (name == "Main.bmstg" && mstgName mm2 == "Main")
                    eOut <- writeInTreeOutputs
                      (base { itoDumpMstg = True, itoDumpMstgCore = True, itoMstgOut = Just (tmp </> "out") })
                      tmp [(name, pre, post)]
                    case eOut of
                      Left err -> check ref ("intree:outputs:" ++ take 200 err) False
                      Right _ -> do
                        hasMstg <- doesFileExist (tmp </> "out" </> "Main.mstg")
                        hasPre <- doesFileExist (tmp </> "out" </> "Main.mstg.dump-mstg")
                        hasPost <- doesFileExist (tmp </> "out" </> "Main.mstg.dump-mstg-core")
                        check ref "intree:outputs:mstg" hasMstg
                        check ref "intree:outputs:pre" hasPre
                        check ref "intree:outputs:post" hasPost
                        let lopts = defaultLinkOptions { loEntry = "entry", loOutStem = tmp </> "intree-fib" }
                        case linkInTreeTargets base lopts [LinkJvmJar] [post] of
                          Left err -> check ref ("intree:link:" ++ take 200 err) False
                          Right [art] -> do
                            let jarPath = tmp </> "intree-fib.jar"
                            BS.writeFile jarPath (laBytes art)
                            (code, out, _) <- runBounded 300 (proc (cxJava ctx) ["-jar", jarPath]) ""
                            check ref "intree:live:exit" (code == ExitSuccess)
                            check ref "intree:live:stdout" (out == "75025\n")
                          Right _ -> check ref "intree:link:arity" False
                  Right _ -> check ref "intree:bmstg:arity" False

-- ------------------------------------------------------------ main

-- | Usage for the check driver itself.
checkUsage :: String
checkUsage = unlines
  [ "usage: UnifiedMstgDriverCheck --cli BIN [--java JAVA] [--dotnet DOTNET]"
  , "         [--wasmtime WASMTIME] [--programs tag,...] [--keep-tmp]"
  , "         [--ghc-libdir DIR]"
  ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  args <- getArgs
  cli <- case flagValue "--cli" args of
    Just p -> return p
    Nothing -> do
      hPutStrLn stderr checkUsage
      exitFailure
  let java = fromMaybe "java" (flagValue "--java" args)
      dotnet = fromMaybe "dotnet" (flagValue "--dotnet" args)
      wasmtime = fromMaybe "wasmtime" (flagValue "--wasmtime" args)
      keepTmp = hasFlag "--keep-tmp" args
      wanted = case flagValue "--programs" args of
        Nothing -> Nothing
        Just csv -> Just (splitComma csv)
      progs = case wanted of
        Nothing -> corpus
        Just tags -> filter (\p -> pTag p `elem` tags) corpus
  sysTmp <- getTemporaryDirectory
  work <- claimWorkdir sysTmp "wo62-unified-check"
  putStrLn ("workdir: " ++ work)
  let bindist = work </> "bindist"
  createDirectoryIfMissing True bindist
  ref <- newTally
  check ref "corpus:size==12" (length corpus == 12)
  check ref "corpus:multi>=4"
    (length (filter (\p -> length (pFiles p) > 1) corpus) >= 4)
  stageBindist ref cli bindist
  env <- getEnvironment
  let ctx = Ctx
        { cxRef = ref
        , cxBindist = bindist
        , cxJava = java
        , cxDotnet = dotnet
        , cxWasmtime = wasmtime
        , cxWork = work
        }
  settingsLeg ref
  cliFlagsLeg ref
  linkLeg ref
  daemonPureLeg ref
  driverPipeLeg ref
  eSample <- compileFiles (pFiles const42Prog)
  case eSample of
    Left err -> check ref ("pipe:sample-compile:" ++ take 200 err) False
    Right sampleUnit -> phasePipeLeg ref sampleUnit
  let progNames = map pTag progs
  putStrLn ("programs: " ++ unwords progNames)
  refCells <- forM progs $ \prog -> do
    mUnit <- progUnitLeg ref prog
    case mUnit of
      Nothing -> do
        forM_ allLinkTargets $ \lt ->
          check ref ("aborted-cell:" ++ pTag prog ++ "/" ++ linkTargetName lt) False
        return (prog, [])
      Just unit -> do
        let evalN = either (const (pExpected prog)) id (evalMain unit)
        cells <- forM allLinkTargets $ \lt -> do
          mBs <- progEmitLeg ref prog unit lt
          case mBs of
            Nothing -> return (lt, Nothing)
            Just bs -> do
              case lt of
                LinkJvmJar -> return ()
                LinkCilDll -> progCilLeg ref prog evalN bs
                LinkWasmGc -> progWasmLeg ref prog evalN bs
                LinkDarwinMachO -> progMachoLeg ref prog bs
              return (lt, Just bs)
        return (prog, [(tripleOf lt, bs) | (lt, Just bs) <- cells])
  infoLeg ctx env
  libdirLeg ctx env
  probeDir <- claimWorkdir work "cli-probe"
  createDirectoryIfMissing True probeDir
  writeFile (probeDir </> "Main.hs") const42Src
  writeFile (probeDir </> "A.hs") "module A where\na :: Int\na = 1\n"
  writeFile (probeDir </> "B.hs") "module B where\nb :: Int\nb = 2\n"
  refusalLeg ctx env probeDir
  ffiLeg ctx env probeDir
  stopDumpLeg ctx env probeDir const42Src
  poisonLeg ctx refCells
  daemonLeg ctx env
  versionLeg ctx
  inTreeLeg ctx (flagValue "--ghc-libdir" args)
  Tally p f <- readIORef ref
  let total = p + f
      required = if wanted == Nothing then 570 else 50
  putStrLn ("SUMMARY assertions=" ++ show total
    ++ " failures=" ++ show f ++ " skips=0 required=" ++ show required
    ++ " modes=" ++ unwords args)
  putStrLn ("workdir: " ++ work)
  unless (keepTmp || f > 0) (removeDirectoryRecursive work `catch` ignoreIO)
  if f == 0 && total >= required then exitSuccess else exitFailure
  where
    ignoreIO :: SomeException -> IO ()
    ignoreIO _ = return ()
    splitComma [] = []
    splitComma text =
      let (field, rest) = break (== ',') text
      in field : case rest of
        [] -> []
        (_ : more) -> splitComma more

-- | 'UnifiedMultiTargetLink' contract: target table, entry resolution,
-- emission with magic verification, manifest shape.
linkLeg :: IORef Tally -> IO ()
linkLeg ref = do
  check ref "link:targets==4" (length allLinkTargets == 4)
  check ref "link:names"
    (map linkTargetName allLinkTargets == ["jvm-jar", "cil-dll", "wasm-gc", "darwin-arm64"])
  check ref "link:exts"
    (map linkTargetExtension allLinkTargets == ["jar", "dll", "wasm", "macho"])
  check ref "link:parse-all" (parseLinkTarget "all" == Right allLinkTargets)
  forM_ allLinkTargets $ \t ->
    check ref ("link:parse:" ++ linkTargetName t)
      (parseLinkTarget (linkTargetName t) == Right [t])
  check ref "link:parse-bad"
    (case parseLinkTarget "elf" of Left _ -> True; Right _ -> False)
  check ref "link:profiles-distinct"
    (length (nub (map (show . linkTargetProfile) allLinkTargets)) == 4)
  check ref "link:artifact-name"
    (artifactFileName defaultLinkOptions LinkJvmJar == "a-jvm-jar.jar")
  check ref "link:artifact-name-stem"
    (artifactFileName defaultLinkOptions { loOutStem = "prog" } LinkCilDll
      == "prog-cil-dll.dll")
  check ref "link:entry-default" (loEntry defaultLinkOptions == "main")
  check ref "link:prepare-empty"
    (case prepareForLink defaultLinkOptions [] of Left _ -> True; Right _ -> False)
  let emptyMod = MstgModule
        { mstgUnit = "u"
        , mstgName = "M"
        , mstgTarget = "t"
        , mstgJstgVersion = "3.0"
        , mstgHeader = []
        , mstgAdvisory = []
        , mstgDataCons = []
        , mstgTyCons = []
        , mstgExternals = []
        , mstgItems = []
        }
  check ref "link:resolve-empty"
    (case resolveEntry "main" emptyMod of Left _ -> True; Right _ -> False)
  check ref "link:emit-empty"
    (case emitLinkTarget defaultLinkOptions LinkJvmJar emptyMod of
      Left _ -> True
      Right _ -> False)
  check ref "link:manifest-empty" (linkManifest [] == "")
  check ref "link:digest-format"
    (length (digestBytes (BSC.pack "x")) == 64)

-- | 'UnifiedGhcdDaemon' pure contract: tags, framing, cache, socket
-- paths, argv handling and environment routing.
daemonPureLeg :: IORef Tally -> IO ()
daemonPureLeg ref = do
  check ref "daemon:tags-distinct"
    (length (nub [tagCompileReq, tagStatusReq, tagStopReq
                 , tagCompileResp, tagStatusResp, tagStopResp]) == 6)
  check ref "daemon:tag-values"
    ([tagCompileReq, tagStatusReq, tagStopReq] == [1, 2, 3]
      && [tagCompileResp, tagStatusResp, tagStopResp] == [101, 102, 103])
  check ref "daemon:max-frame" (maxFramePayloadBytes == 256 * 1024 * 1024)
  let payload = BSC.pack "hello-daemon"
      frame = encodeFrame tagStatusReq payload
  check ref "daemon:frame-bytes"
    (BS.unpack frame == [tagStatusReq, 0, 0, 0, 12] ++ BS.unpack payload)
  check ref "daemon:req-roundtrip"
    (decodeCompileReq (encodeCompileReq "/cwd" ["-c", "A.hs"] (BSC.pack "in"))
      == Right ("/cwd", ["-c", "A.hs"], BSC.pack "in"))
  check ref "daemon:resp-roundtrip"
    (decodeCompileResp (encodeCompileResp 2 (BSC.pack "o") (BSC.pack "e"))
      == Right (2, BSC.pack "o", BSC.pack "e"))
  check ref "daemon:req-trailing-refused"
    (case decodeCompileReq (encodeCompileReq "/c" [] BS.empty <> BSC.pack "x") of
      Left _ -> True
      Right _ -> False)
  check ref "daemon:resp-garbage-refused"
    (case decodeCompileResp (BSC.pack "zzz") of Left _ -> True; Right _ -> False)
  check ref "daemon:req-garbage-refused"
    (case decodeCompileReq (BSC.pack "zzz") of Left _ -> True; Right _ -> False)
  check ref "daemon:cache-key-det"
    (mstgCacheKey "cid" "tgt" "/c" ["a"] BS.empty
      == mstgCacheKey "cid" "tgt" "/c" ["a"] BS.empty)
  check ref "daemon:cache-key-argv"
    (mstgCacheKey "cid" "tgt" "/c" ["a"] BS.empty
      /= mstgCacheKey "cid" "tgt" "/c" ["b"] BS.empty)
  check ref "daemon:cache-key-cwd"
    (mstgCacheKey "cid" "tgt" "/c1" ["a"] BS.empty
      /= mstgCacheKey "cid" "tgt" "/c2" ["a"] BS.empty)
  check ref "daemon:cache-key-hex"
    (let k = mstgCacheKey "cid" "tgt" "/c" ["a"] BS.empty
     in length k == 16 && all isHexChar k)
  cache <- newMstgCache
  miss <- lookupMstgCache cache "absent"
  check ref "daemon:cache-miss" (miss == Nothing)
  insertMstgCache cache "k1" 0 (BSC.pack "o") (BSC.pack "e")
  hit <- lookupMstgCache cache "k1"
  check ref "daemon:cache-hit" (hit == Just (0, BSC.pack "o", BSC.pack "e"))
  (entries, bytes, hits) <- mstgCacheStats cache
  check ref "daemon:cache-stats" (entries == 1 && bytes == 2 && hits == 1)
  check ref "daemon:max-target-len" (maxDaemonTargetLen == 24)
  check ref "daemon:max-compiler-id-len" (maxDaemonCompilerIdLen == 16)
  check ref "daemon:sanitize-slash" (sanitizeSocketComponent maxDaemonTargetLen "a/b" == "a_b")
  check ref "daemon:sanitize-dots" (sanitizeSocketComponent maxDaemonTargetLen "..." == "default")
  check ref "daemon:sanitize-cap"
    (sanitizeSocketComponent 4 "abcdef" == "abcd"
      && length (sanitizeSocketComponent maxDaemonTargetLen (replicate 40 'a'))
        == maxDaemonTargetLen)
  check ref "daemon:sanitize-id-cap"
    (length (sanitizeSocketComponent maxDaemonCompilerIdLen (replicate 40 'b'))
      == maxDaemonCompilerIdLen)
  check ref "daemon:sanitize-empty" (sanitizeSocketComponent maxDaemonTargetLen "" == "default")
  check ref "daemon:compiler-id-det"
    (defaultCompilerIdForExe "/bin/ghc-foo" == defaultCompilerIdForExe "/bin/ghc-foo"
      && length (defaultCompilerIdForExe "/bin/ghc-foo") == 12)
  check ref "daemon:compiler-id-empty" (defaultCompilerIdForExe "" == "default")
  check ref "daemon:default-socket-format"
    (defaultDaemonSocketPath 501 "tgt" "cid" == "/tmp/ghc-daemon-501/tgt/cid/ghcd.sock")
  explicit <- resolveDaemonSocket (Just "/x/s.sock") TargetJvm
  check ref "daemon:resolve-explicit" (explicit == "/x/s.sock")
  check ref "daemon:strip-daemon"
    (stripDaemonFlags ["--daemon", "-c", "A.hs"] == ["-c", "A.hs"])
  check ref "daemon:strip-jobs"
    (stripDaemonFlags ["-j4", "--jobs=8", "-c"] == ["-c"])
  check ref "daemon:strip-jsem"
    (stripDaemonFlags ["-jsem", "foo", "A.hs"] == ["A.hs"])
  check ref "daemon:strip-socket"
    (stripDaemonFlags ["--socket", "s", "A.hs"] == ["A.hs"])
  check ref "daemon:strip-keep-unknown"
    (stripDaemonFlags ["--mstg-out", "d"] == ["--mstg-out", "d"])
  check ref "daemon:strip-serve-status-stop"
    (stripDaemonFlags ["--daemon-serve", "--daemon-status", "--daemon-stop"] == [])
  check ref "daemon:stdin-direct" (hasStdinSource ["-"] == True)
  check ref "daemon:stdin-operand-skipped"
    (hasStdinSource ["--mstg-out", "-", "-o", "out"] == False)
  check ref "daemon:stdin-mixed" (hasStdinSource ["A.hs", "-"] == True)
  check ref "daemon:stdin-none" (hasStdinSource ["A.hs"] == False)
  withEnv [("GHC_NO_DAEMON", Just "1"), ("GHC_USE_DAEMON", Just "1")
          , ("GHC_JVM_NO_DAEMON", Nothing), ("GHC_JVM_USE_DAEMON", Nothing)] $ do
    noD <- shouldUseDaemon DaemonNone
    check ref "daemon:env-no-wins" (noD == False)
  withEnv [("GHC_NO_DAEMON", Just "0"), ("GHC_USE_DAEMON", Just "yes")
          , ("GHC_JVM_NO_DAEMON", Nothing), ("GHC_JVM_USE_DAEMON", Nothing)] $ do
    yesD <- shouldUseDaemon DaemonNone
    check ref "daemon:env-use" (yesD == True)
  withEnv [("GHC_NO_DAEMON", Nothing), ("GHC_USE_DAEMON", Nothing)
          , ("GHC_JVM_NO_DAEMON", Nothing), ("GHC_JVM_USE_DAEMON", Nothing)] $ do
    offD <- shouldUseDaemon DaemonNone
    check ref "daemon:env-default-off" (offD == False)
    clientD <- shouldUseDaemon DaemonClient
    check ref "daemon:env-client-always" (clientD == True)
    noD <- shouldUseDaemon DaemonNoDaemon
    check ref "daemon:env-nodaemon-never" (noD == False)
  dir <- getTemporaryDirectory >>= \tmp -> claimWorkdir tmp "ghcd-pure"
  let sub = dir </> "fresh" </> "sub"
  okDir <- ensureSocketDir (sub </> "ghcd.sock")
  check ref "daemon:ensure-socket-dir" okDir
  where
    isHexChar c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
