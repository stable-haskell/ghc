-- SPDX-License-Identifier: Apache-2.0
-- | End-to-end verification and benchmark check for the Phase B
-- MSTG -> LLVM bitcode path ('MstgToLlvmBitcode').
--
-- The check drives the @mstg-llvm-driver@ binary over real Haskell
-- sources and validates the emitted @.bc@ files against independent
-- LLVM oracles plus pinned native @ghc -O2@ execution oracles:
--
-- * differential tests: scalar recursion (@fib@/@tak@/@collatz@),
--   100M-iteration @tailSum@/@wordBitOps@ 'ByteArray#' loops,
--   @Tree@/@List@ ADTs + @nqueens@ pattern matching, unboxed-tuple
--   multi-return, and a lazy-sharing diamond that must evaluate its
--   shared thunk exactly once. Every test compiles with an empty
--   @PATH@ (proving zero external @opt@/@llc@/@llvm-as@ dependency),
--   every emitted @.bc@ must pass LLVM 21 @llvm-bcanalyzer@ and
--   @opt -passes='verify,default<O2>'@, no @.ll@ file may remain under
--   the output dir, every @.bc@ must survive LLVM 16 @llvm-dis@, and
--   @--link-exe@ under a minimal @PATH@ must produce a binary whose
--   stdout matches the pinned native oracle byte-for-byte.
-- * benchmark test: the 100M-iteration @tailSum@/@wordBitOps@ program
--   is timed wall-clock, its @.bc@ is run through
--   @opt -passes='default<O2>' -pass-remarks=loop-vectorize@ (which
--   must report a vectorized loop), the @-O2@ disassembly must carry
--   a native vector type, and @llc@ assembly must show NEON vector
--   instructions (ARM64 @.2d@/@.4s@-class suffixes).
--
-- Usage:
--
-- > MstgToLlvmBitcodeCheck <mstg-llvm-driver>
--
-- or set @BITCODE_DRIVER_BIN@. The driver consumes one test @.hs@
-- file per test via @--from-jstg SRC --hs-producer TOK... -- -o OUT.bc@:
-- @MSTG_HS_PRODUCER@ (space-separated, required) is the producer
-- template whose tokens substitute @{hs}@ (the test source) and
-- @{json}@ (the owned scratch @.jstg.json@ path); every token should
-- be an absolute path so the empty-@PATH@ proof holds.
-- @MSTG_DRIVER_ARGS@ (space-separated) is appended to every driver
-- invocation (e.g. a future @--main NAME@ override). Tool paths
-- default to the pinned @/nix/store@ binaries (@LLVM21_BIN@,
-- @LLVM16_BIN@, @LLC21_BIN@, @CLANG_BIN@ override them). All scratch
-- stays under @/tmp/wt-llvm-phase-b-check@, never in the worktree.
-- Exit @0@ iff every check passes.
module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (unless, when)
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf, isPrefixOf)
import Jstg.Json (JVal (..))
import qualified Data.Map.Strict as Map
import Jstg.Ast
  ( AstArg (..)
  , AstBind (..)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (..)
  , AstOperation (..)
  , AstRep (..)
  , AstRhs (..)
  , Entity (..)
  )
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgLlvmMultiLink (LinkMember (..), sealLinkUnit)
import MstgToLlvmBitcode
  ( InfoLayout (..)
  , lowerDocWith
  , lowerDocWithLayoutTarget
  , normalizeDocVersion
  , rtsInterface
  )
import LlvmProtoTable (CanonicalFuncProto (..))
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , listDirectory
  , removeDirectoryRecursive
  )
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import System.FilePath (takeDirectory, takeExtension, takeFileName, (</>))
import System.IO (hPutStrLn, stderr)
import System.Process
  ( CreateProcess (..)
  , createProcess
  , proc
  , readProcessWithExitCode
  , waitForProcess
  )
import Text.Printf (printf)

-- ---------------------------------------------------------------------------
-- * Configuration
-- ---------------------------------------------------------------------------

tmpRoot :: FilePath
tmpRoot = "/tmp/wt-llvm-phase-b-check"

emptyPathEnv :: [(String, String)]
emptyPathEnv = [("PATH", "")]

minimalPathEnv :: [(String, String)]
minimalPathEnv = [("PATH", "/usr/bin:/bin")]

-- Note [LLVM tool discovery]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Tool binaries resolve in priority order: the @*_BIN@ env entry wins, then
-- the pinned @/nix/store@ toolchain (exact versioned pin, checked with
-- 'doesFileExist'), then @PATH@ via 'findExecutable', then a non-store
-- system fallback (also existence-checked), else @Nothing@ (clean
-- @SKIP ... (tool absent)@). Store pins resolve BEFORE @PATH@ so a stray
-- @ghc-9.8.4@ or LLVM 21 on @PATH@ can never hijack the pinned @ghc-9.14@
-- / LLVM 16 oracle (task-87514); non-store system defaults resolve AFTER
-- @PATH@ so a Nix toolchain wins, and Linux runners without the macOS
-- store hash fall through to @PATH@ cleanly. A missing tool is never
-- invoked (no @posix_spawnp: does not exist@ crash).
pinnedLLVM21Dir :: FilePath
pinnedLLVM21Dir = "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin"

pinnedLLVM16Dir :: FilePath
pinnedLLVM16Dir = "/nix/store/1hy3d8aydg0cvzzi8yvj976p7j9cbxpm-llvm-16.0.6/bin"

pinnedLlcFile :: FilePath
pinnedLlcFile = "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llc"

pinnedClangFile :: FilePath
pinnedClangFile =
  "/nix/store/2yfrcmkvspsrjhj283gdawqp37aghxva-clang-wrapper-21.1.8/bin/clang"

pinnedFeFile :: FilePath
pinnedFeFile =
  "/nix/store/l26qm2ls6ckmcpgzmxq9k4ddswa041qa-ghc-jvm-frontend-0.1/bin/ghc-jvm-frontend"

pinnedGhcFile :: FilePath
pinnedGhcFile =
  "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"

-- | Tools the phase-B suites need from an LLVM 21 bin dir.
llvm21Tools :: [String]
llvm21Tools = ["llvm-bcanalyzer", "opt", "llvm-dis", "llvm-link"]

-- | 'resolveToolDir envVar tools pinned': env dir first (when it carries
-- every tool), then the pinned store dir (only when it exists with every
-- tool), then the @PATH@ dir of the first tool (when it carries every
-- tool). Never resolves to a missing dir. Pinned-before-@PATH@ keeps a
-- stray LLVM 21 on @PATH@ from hijacking the pinned LLVM 16 oracle
-- (task-87514).
resolveToolDir :: String -> [String] -> FilePath -> IO (Maybe FilePath)
resolveToolDir envVar tools pinned = do
  mEnv <- lookupEnv envVar
  case mEnv of
    Just dir | not (null dir) -> do
      ok <- dirHasTools dir
      if ok then return (Just dir) else checkPinned
    _ -> checkPinned
  where
    checkPinned = do
      ok <- dirHasTools pinned
      if ok then return (Just pinned) else checkPath
    checkPath = case tools of
      [] -> return Nothing
      (firstTool : _) -> do
        mFound <- findExecutable firstTool
        case mFound of
          Just p -> do
            let dir = takeDirectory p
            ok <- dirHasTools dir
            return (if ok then Just dir else Nothing)
          Nothing -> return Nothing
    dirHasTools dir =
      fmap and (mapM (doesFileExist . (dir </>)) tools)

-- | 'resolveToolFile envVar pinned': env file first, then the pinned file
-- when it is a @/nix/store@ pin and exists, then @PATH@ by basename, then
-- a non-store system fallback (only when it exists). Never a missing path.
-- Store pins resolve BEFORE @PATH@ (task-87514: pinned @ghc-9.14@ beats a
-- @ghc-9.8.4@ on @PATH@); system defaults resolve AFTER @PATH@.
resolveToolFile :: String -> FilePath -> IO (Maybe FilePath)
resolveToolFile envVar pinned = do
  mEnv <- lookupEnv envVar
  case mEnv of
    Just p | not (null p) -> do
      ok <- doesFileExist p
      if ok then return (Just p) else checkPinned
    _ -> checkPinned
  where
    isStore = "/nix/store/" `isPrefixOf` pinned
    checkPinned
      | isStore = do
          ok <- doesFileExist pinned
          if ok then return (Just pinned) else checkPath
      | otherwise = checkPath
    checkPath = do
      mFound <- findExecutable (takeFileName pinned)
      case mFound of
        Just p -> return (Just p)
        Nothing
          | isStore -> return Nothing
          | otherwise -> do
              ok <- doesFileExist pinned
              return (if ok then Just pinned else Nothing)

llvm21Bin :: IO (Maybe FilePath)
llvm21Bin = resolveToolDir "LLVM21_BIN" llvm21Tools pinnedLLVM21Dir

llvm16Bin :: IO (Maybe FilePath)
llvm16Bin = resolveToolDir "LLVM16_BIN" ["llvm-dis"] pinnedLLVM16Dir

llcBin :: IO (Maybe FilePath)
llcBin = resolveToolFile "LLC21_BIN" pinnedLlcFile

clangBin :: IO (Maybe FilePath)
clangBin = resolveToolFile "CLANG_BIN" pinnedClangFile

feBin :: IO (Maybe FilePath)
feBin = resolveToolFile "FE_BIN" pinnedFeFile

nativeGhc :: IO (Maybe FilePath)
nativeGhc = resolveToolFile "NATIVE_GHC" pinnedGhcFile

-- Note [ThinLTO dead-strip nm gate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The @unusedDead@/@hotAdd@ dead-strip legs inspect the linked @app@
-- with @nm -g@. The link is only attempted when @clang@ resolved (the
-- suite SKIPs unless every tool resolved), so a missing @app@ is a link
-- failure and fails closed, never SKIPs (See Note [Dead-strip skip
-- propagation] in 'LlvmBitcodeWriterCheck': the same skip-propagation
-- rule). @nm@ itself is resolved like every other tool: when @nm@ is
-- absent the leg SKIPs cleanly instead of failing on a spawn error or
-- on a hardcoded @\/usr\/bin\/nm@ that does not exist on NixOS. When
-- both @app@ and @nm@ are present the dead-strip assertion is enforced
-- unchanged (macOS behavior preserved).
nmBin :: IO (Maybe FilePath)
nmBin = resolveToolFile "NM_BIN" "/usr/bin/nm"

driverFromArgs :: [String] -> IO FilePath
driverFromArgs args = case args of
  (drv : _) -> return drv
  [] -> do
    found <- lookupEnv "BITCODE_DRIVER_BIN"
    case found of
      Just drv -> return drv
      Nothing -> do
        hPutStrLn stderr
          "usage: MstgToLlvmBitcodeCheck <mstg-llvm-driver> \
          \(or set BITCODE_DRIVER_BIN)"
        exitWith (ExitFailure 2)

-- | Producer template for @--hs-producer@ (@MSTG_HS_PRODUCER@,
-- space-separated, required). Tokens substitute @{hs}@ and @{json}@.
hsProducer :: IO [String]
hsProducer = do
  found <- lookupEnv "MSTG_HS_PRODUCER"
  case found of
    Just flags
      | not (null (words flags)) -> return (words flags)
    _ -> do
      hPutStrLn stderr
        "MstgToLlvmBitcodeCheck: MSTG_HS_PRODUCER is required \
        \(space-separated --hs-producer template with {hs}/{json})"
      exitWith (ExitFailure 2)

-- | Extra driver flags (e.g. a @--main NAME@ override),
-- space-separated, appended after @--@ in every driver invocation.
extraDriverArgs :: IO [String]
extraDriverArgs = do
  found <- lookupEnv "MSTG_DRIVER_ARGS"
  case found of
    Just flags -> return (words flags)
    Nothing -> return []

-- ---------------------------------------------------------------------------
-- * Harness
-- ---------------------------------------------------------------------------

report :: String -> Bool -> IO Bool
report label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

check :: String -> IO Bool -> IO Bool
check label action = do
  ok <- action
  _ <- report label ok
  return ok

requireFile :: String -> FilePath -> IO Bool
requireFile label path = do
  exists <- doesFileExist path
  unless exists $
    hPutStrLn stderr ("missing executable for " ++ label ++ ": " ++ path)
  report ("tool present: " ++ label) exists

-- | Run a tool with the ambient environment, capturing output. Prints
-- stderr (truncated) on failure. Exception-safe: a vanished binary reports
-- failure instead of crashing the harness with @posix_spawnp: does not
-- exist@.
runTool :: FilePath -> [String] -> IO Bool
runTool cmd args = do
  r <- try (readProcessWithExitCode cmd args "")
    :: IO (Either SomeException (ExitCode, String, String))
  case r of
    Right (ExitSuccess, _, _) -> return True
    Right (ExitFailure n, _, err) -> do
      hPutStrLn stderr
        ("command failed (" ++ show n ++ "): " ++ unwords (cmd : args))
      hPutStrLn stderr (take 2000 err)
      return False
    Left e -> do
      hPutStrLn stderr
        ("command failed (spawn): " ++ unwords (cmd : args) ++ "\n" ++ show e)
      return False

-- | Exception-safe 'runCapture': a spawn failure fails closed as
-- @ExitFailure 127@ instead of crashing the harness.
runCapture :: FilePath -> [String] -> IO (ExitCode, String, String)
runCapture cmd args = do
  r <- try (readProcessWithExitCode cmd args "")
    :: IO (Either SomeException (ExitCode, String, String))
  case r of
    Right triple -> return triple
    Left e -> return (ExitFailure 127, "", show e)

-- | Run a command with a fully controlled environment (used for empty
-- or minimal @PATH@ proofs). stdout/stderr are inherited.
runWithEnv :: [(String, String)] -> FilePath -> [String] -> IO ExitCode
runWithEnv vars cmd args = do
  (_, _, _, ph) <-
    createProcess (proc cmd args) { env = Just vars }
  waitForProcess ph

isOk :: ExitCode -> Bool
isOk code = case code of
  ExitSuccess -> True
  ExitFailure _ -> False

walkFiles :: FilePath -> IO [FilePath]
walkFiles dir = do
  entries <- listDirectory dir
  fmap concat (mapM (walkEntry dir) entries)

walkEntry :: FilePath -> String -> IO [FilePath]
walkEntry dir entry = do
  let path = dir </> entry
  isDir <- doesDirectoryExist path
  if isDir
    then walkFiles path
    else return [path]

resetDir :: FilePath -> IO ()
resetDir dir = do
  exists <- doesDirectoryExist dir
  when exists (removeDirectoryRecursive dir)
  createDirectoryIfMissing True dir

-- ---------------------------------------------------------------------------
-- * Version-gate test (slice-local V-opt intake, no tools needed)
-- ---------------------------------------------------------------------------

-- | A minimal document shell carrying the given version stamp.
miniDoc :: String -> JVal
miniDoc version = JObj
  [ ("format", JStr "jstg")
  , ("version", JStr version)
  , ("bindings", JArr [])
  ]

-- | A @2.3-draft@ shell with the flat advisory fact keys at two depths.
factsDoc :: JVal
factsDoc = JObj
  [ ("format", JStr "jstg")
  , ("version", JStr "2.3-draft")
  , ("bindings", JArr
      [ JObj [ ("kind", JStr "bind")
             , ("tag_sig", JStr "con_tag_1")
             , ("cpr", JStr "flat_con")
             , ("body", JObj [ ("kind", JStr "let")
                             , ("one_shot", JArr [JBool True])
                             , ("strictness", JArr [JStr "S"])
                             ])
             ]
      ])
  ]

-- | True iff any advisory 2.3 fact key survives anywhere in the value.
hasFacts :: JVal -> Bool
hasFacts (JObj fields) =
  any (\(key, value) -> key `elem` factKeys || hasFacts value) fields
hasFacts (JArr values) = any hasFacts values
hasFacts _ = False

-- | The four flat advisory fact keys the 2.3 frontend adds (mirrors
-- 'MstgToLlvmBitcode.normalizeDocVersion'; the test fails if the two
-- drift apart because the strip would leave a key 'hasFacts' sees).
factKeys :: [String]
factKeys = ["tag_sig", "cpr", "one_shot", "strictness"]

-- | True iff the document stamps exactly the given version.
stamps :: String -> JVal -> Bool
stamps want (JObj fields) = lookup "version" fields == Just (JStr want)
stamps _ _ = False

versionGateTest :: IO Bool
versionGateTest = do
  okKeep <- check "version-gate: 2.2 passes through unchanged" $
    return (normalizeDocVersion (miniDoc "2.2-draft") == Right (miniDoc "2.2-draft"))
  okPromote <- check "version-gate: 2.3 restamps to 2.2 with facts stripped" $
    return (case normalizeDocVersion factsDoc of
      Right doc -> stamps "2.2-draft" doc && not (hasFacts doc)
      Left _ -> False)
  okOld <- check "version-gate: 2.1 refused" $
    return (isLeft (normalizeDocVersion (miniDoc "2.1-draft")))
  okMissing <- check "version-gate: missing version refused" $
    return (isLeft (normalizeDocVersion (JObj [("format", JStr "jstg")])))
  okShape <- check "version-gate: non-object refused" $
    return (isLeft (normalizeDocVersion (JArr [])))
  okUnrelated <- check "version-gate: unrelated keys survive the 2.3 strip" $
    return (case normalizeDocVersion factsDoc of
      Right (JObj fields) -> case lookup "bindings" fields of
        Just (JArr [JObj entry]) -> lookup "kind" entry == Just (JStr "bind")
        _ -> False
      _ -> False)
  return (and [okKeep, okPromote, okOld, okMissing, okShape, okUnrelated])

-- ---------------------------------------------------------------------------
-- * Test sources (pinned native @ghc -O2@ oracles in 'expectedOut')
-- ---------------------------------------------------------------------------

scalarSrc :: String
scalarSrc = unlines
  [ "module Main (main) where"
  , ""
  , "fib :: Int -> Int"
  , "fib 0 = 0"
  , "fib 1 = 1"
  , "fib n = fib (n - 1) + fib (n - 2)"
  , ""
  , "tak :: Int -> Int -> Int -> Int"
  , "tak x y z"
  , "  | x <= y    = z"
  , "  | otherwise = tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)"
  , ""
  , "collatz :: Int -> Int"
  , "collatz = go 0"
  , "  where"
  , "    go acc 1 = acc"
  , "    go acc n"
  , "      | even n    = go (acc + 1) (n `div` 2)"
  , "      | otherwise = go (acc + 1) (3 * n + 1)"
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  print (fib 25)"
  , "  print (tak 21 14 7)"
  , "  print (collatz 27)"
  , "  print (collatz 871)"
  , "  print (fib 20 + tak 12 8 4 + collatz 100)"
  ]

scalarExpected :: String
scalarExpected = "75025\n14\n111\n178\n6795\n"

-- | 100M-iteration 'ByteArray#' loops: a tail-recursive word sum over
-- a 1M-word buffer repeated 100x, plus an in-place
-- xor/rotate/add word pass repeated 100x. Also the benchmark input.
loopsSrc :: String
loopsSrc = unlines
  [ "{-# LANGUAGE MagicHash #-}"
  , "{-# LANGUAGE UnboxedTuples #-}"
  , "module Main (main) where"
  , ""
  , "import GHC.Exts"
  , "import GHC.IO (IO (..))"
  , ""
  , "bufWords :: Int"
  , "bufWords = 1000000"
  , ""
  , "benchReps :: Int"
  , "benchReps = 100"
  , ""
  , "sizeBytes :: Int"
  , "sizeBytes = bufWords * 8"
  , ""
  , "fillBuf :: MutableByteArray# s -> Int# -> Int# -> State# s -> State# s"
  , "fillBuf marr i end s = case i ==# end of"
  , "  1# -> s"
  , "  _ -> case writeWordArray# marr i (int2Word# i) s of"
  , "    s1 -> fillBuf marr (i +# 1#) end s1"
  , ""
  , "sumBuf :: ByteArray# -> Int# -> Int# -> Word# -> Word#"
  , "sumBuf arr i end acc = case i ==# end of"
  , "  1# -> acc"
  , "  _ -> sumBuf arr (i +# 1#) end (acc `plusWord#` indexWordArray# arr i)"
  , ""
  , "tailSum :: ByteArray# -> Int# -> Int -> Word -> Word"
  , "tailSum arr end = go"
  , "  where"
  , "    go r acc"
  , "      | r <= 0 = acc"
  , "      | otherwise = case sumBuf arr 0# end (int2Word# 0#) of"
  , "          w -> go (r - 1) (acc + W# w)"
  , ""
  , "bitopPass :: MutableByteArray# s -> Int# -> Int# -> State# s -> State# s"
  , "bitopPass marr i end s = case i ==# end of"
  , "  1# -> s"
  , "  _ -> case readWordArray# marr i s of"
  , "    (# s1, w #) ->"
  , "      let w1 = w `xor#` timesWord# (int2Word# i) 0x9E3779B97F4A7C15##"
  , "          w2 = (w1 `uncheckedShiftL#` 13#) `or#` (w1 `uncheckedShiftRL#` 51#)"
  , "          w3 = w2 `plusWord#` int2Word# i"
  , "      in case writeWordArray# marr i w3 s1 of"
  , "        s2 -> bitopPass marr (i +# 1#) end s2"
  , ""
  , "bitopOuter :: MutableByteArray# s -> Int# -> Int -> State# s -> State# s"
  , "bitopOuter marr end r s"
  , "  | r <= 0 = s"
  , "  | otherwise = case bitopPass marr 0# end s of"
  , "      s1 -> bitopOuter marr end (r - 1) s1"
  , ""
  , "unIO :: IO a -> State# RealWorld -> (# State# RealWorld, a #)"
  , "unIO (IO f) = f"
  , ""
  , "main :: IO ()"
  , "main = IO $ \\s0 ->"
  , "  case newByteArray# size# s0 of"
  , "    (# s1, marr #) -> case fillBuf marr 0# end# s1 of"
  , "      s2 -> case unsafeFreezeByteArray# marr s2 of"
  , "        (# s3, arr #) ->"
  , "          let tot = tailSum arr end# benchReps 0"
  , "          in case newByteArray# size# s3 of"
  , "            (# s4, marr2 #) -> case fillBuf marr2 0# end# s4 of"
  , "              s5 -> case bitopOuter marr2 end# benchReps s5 of"
  , "                s6 -> case unsafeFreezeByteArray# marr2 s6 of"
  , "                  (# s7, arr2 #) ->"
  , "                    case sumBuf arr2 0# end# (int2Word# 0#) of"
  , "                      chk ->"
  , "                        case unIO (print tot) s7 of"
  , "                          (# s8, () #) -> case unIO (print (W# chk)) s8 of"
  , "                            (# s9, () #) -> case unIO (print (bufWords * benchReps)) s9 of"
  , "                              (# s10, () #) -> (# s10, () #)"
  , "  where"
  , "    I# end# = bufWords"
  , "    I# size# = sizeBytes"
  ]

loopsExpected :: String
loopsExpected = "49999950000000\n5410995426996022547\n100000000\n"

adtSrc :: String
adtSrc = unlines
  [ "module Main (main) where"
  , ""
  , "data Tree = Leaf Int | Node Tree Tree"
  , ""
  , "treeSum :: Tree -> Int"
  , "treeSum (Leaf n) = n"
  , "treeSum (Node l r) = treeSum l + treeSum r"
  , ""
  , "sampleTree :: Tree"
  , "sampleTree = Node (Leaf 10) (Node (Leaf 20) (Node (Leaf 30) (Leaf 40)))"
  , ""
  , "queens :: Int -> Int"
  , "queens n = go 0 []"
  , "  where"
  , "    go r placed"
  , "      | r == n = 1"
  , "      | otherwise = sum [ go (r + 1) (c : placed) | c <- [0 .. n - 1], safe c r placed ]"
  , "    safe c r placed = and [ c /= p && abs (c - p) /= r - r' | (r', p) <- zip [0..] (reverse placed) ]"
  , ""
  , "listTest :: Int"
  , "listTest = foldr (+) 0 (filter even (map (* 3) [1 .. 10000]))"
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  print (treeSum sampleTree)"
  , "  print listTest"
  , "  print (queens 8)"
  , "  print (queens 10)"
  ]

adtExpected :: String
adtExpected = "100\n75015000\n92\n724\n"

unboxedSrc :: String
unboxedSrc = unlines
  [ "{-# LANGUAGE MagicHash #-}"
  , "{-# LANGUAGE UnboxedTuples #-}"
  , "module Main (main) where"
  , ""
  , "import GHC.Exts"
  , ""
  , "multi :: Int -> Double -> (# Int, Int, Double #)"
  , "multi (I# x) (D# d) = (# I# (x +# 1#), I# (x *# 2#), D# (d +## 1.5##) #)"
  , ""
  , "swapAdd :: Int -> Int -> (# Int, Int #)"
  , "swapAdd (I# a) (I# b) = (# I# (b +# a), I# (a -# b) #)"
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  case multi 20 2.5 of"
  , "    (# a, b, c #) -> print (a, b, c)"
  , "  case swapAdd 30 12 of"
  , "    (# x, y #) -> print (x, y)"
  ]

unboxedExpected :: String
unboxedExpected = "(21,40,4.0)\n(42,18)\n"

-- | Lazy-sharing diamond: @d@ is shared and forced twice through
-- @(d + d)@; the counter must read exactly @1@ afterwards.
sharingSrc :: String
sharingSrc = unlines
  [ "module Main (main) where"
  , ""
  , "import Data.IORef"
  , "import System.IO.Unsafe (unsafePerformIO)"
  , ""
  , "counter :: IORef Int"
  , "counter = unsafePerformIO (newIORef 0)"
  , "{-# NOINLINE counter #-}"
  , ""
  , "expensive :: Int"
  , "expensive = unsafePerformIO (modifyIORef' counter (+ 1) >> return (sum [1 .. 1000000]))"
  , "{-# NOINLINE expensive #-}"
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  let d = expensive + expensive"
  , "  print (d + d)"
  , "  print =<< readIORef counter"
  ]

sharingExpected :: String
sharingExpected = "2000002000000\n1\n"

-- ---------------------------------------------------------------------------
-- * Differential test (one Haskell program end to end)
-- ---------------------------------------------------------------------------

-- | Every @.bc@ under the output dir must pass LLVM 21
-- @llvm-bcanalyzer@ and @opt -passes='verify,default<O2>'@.
verifyEveryBc :: FilePath -> FilePath -> IO Bool
verifyEveryBc l21 out = do
  files <- walkFiles out
  let bcs = filter ((== ".bc") . takeExtension) files
  printf "  .bc files: %d\n" (length bcs)
  nonEmpty <- check "non-empty .bc set" (return (not (null bcs)))
  oks <- mapM verifyOne bcs
  return (and (nonEmpty : oks))
  where
    verifyOne bc = do
      ok1 <- check ("bcanalyzer-21 " ++ bc) $
        runTool (l21 </> "llvm-bcanalyzer") [bc]
      ok2 <- check ("opt-verify-O2 " ++ bc) $
        runTool (l21 </> "opt")
          ["-passes=verify,default<O2>", "-disable-output", bc]
      return (ok1 && ok2)

-- | Every @.bc@ must also survive the older LLVM 16 disassembler.
dis16EveryBc :: FilePath -> FilePath -> FilePath -> IO Bool
dis16EveryBc l16 out name = do
  files <- walkFiles out
  let bcs = filter ((== ".bc") . takeExtension) files
  oks <- mapM disOne (zip bcs [0 :: Int ..])
  return (and oks)
  where
    disOne (bc, i) = check ("llvm-dis-16 " ++ bc) $
      runTool (l16 </> "llvm-dis")
        ["-o", out </> name ++ "-16-" ++ show i ++ ".ll", bc]

-- | IR quality gate over disassembled text: the mandatory whole-module
-- contract demands zero pointer\/integer laundering and zero pointer
-- bitcasts in every emitted @.bc@. Numeric float\<-\>int bitcasts
-- (which never mention @ptr@) stay allowed, and @opt -passes=verify@
-- (run by 'verifyEveryBc') covers call prototype agreement.
auditZeroPtrIntCasts :: FilePath -> FilePath -> String -> IO Bool
auditZeroPtrIntCasts llvmDis bc label = do
  (code, ll, err) <- readProcessWithExitCode llvmDis ["-o", "-", bc] ""
  if not (isOk code)
    then do
      hPutStrLn stderr ("llvm-dis failed on " ++ bc ++ ": " ++ take 500 err)
      report (label ++ ": disassembles for cast audit") False
    else do
      let lns = lines ll
          has needle l = needle `isInfixOf` l
          ptrtoints = length (filter (has "ptrtoint") lns)
          inttoptrs = length (filter (has "inttoptr") lns)
          ptrBitcasts =
            length (filter (\l -> has "bitcast" l && has "ptr" l) lns)
      printf "  %s casts: ptrtoint=%d inttoptr=%d ptr-bitcast=%d\n"
        label ptrtoints inttoptrs ptrBitcasts
      ok1 <- report (label ++ ": zero ptrtoint") (ptrtoints == 0)
      ok2 <- report (label ++ ": zero inttoptr") (inttoptrs == 0)
      ok3 <- report (label ++ ": zero pointer bitcasts") (ptrBitcasts == 0)
      return (ok1 && ok2 && ok3)

differentialTest :: FilePath -> [String] -> [String] -> FilePath -> FilePath
                 -> FilePath -> String -> String -> String -> String -> IO Bool
differentialTest drv extra prod l21 l16 clang name file src expected = do
  let dir = tmpRoot </> name
      srcDir = dir </> "src"
      out = dir </> "out"
      outLink = dir </> "link"
      mainHs = srcDir </> file
      bc = out </> "Main.bc"
      linkBc = outLink </> "Main.bc"
      app = outLink </> "app"
      baseArgs = ["--from-jstg", mainHs, "--hs-producer"] ++ prod ++ ["--"] ++ extra
  resetDir dir
  resetDir srcDir
  resetDir out
  resetDir outLink
  writeFile mainHs src
  ok1 <- check (name ++ ": --from-jstg succeeds with empty PATH") $ do
    code <- runWithEnv emptyPathEnv drv (baseArgs ++ ["-o", bc])
    bcExists <- doesFileExist bc
    return (isOk code && bcExists)
  ok2 <- check (name ++ ": zero .ll text under test dir") $ do
    files <- walkFiles dir
    return (null (filter ((== ".ll") . takeExtension) files))
  ok3 <- verifyEveryBc l21 dir
  ok4 <- dis16EveryBc l16 dir name
  ok4b <- check (name ++ ": zero ptr/int casts in disassembly") $
    auditZeroPtrIntCasts (l16 </> "llvm-dis") bc name
  ok5 <- check (name ++ ": --link-exe with minimal PATH") $ do
    code <- runWithEnv minimalPathEnv drv
      (baseArgs ++ ["-o", linkBc, "--link-exe", app, "--clang-bin", clang])
    appExists <- doesFileExist app
    return (isOk code && appExists)
  ok6 <- check (name ++ ": stdout matches native oracle byte-for-byte") $ do
    appOk <- doesFileExist app
    if not appOk
      then return False
      else do
        (code, stdoutStr, _) <- runCapture app []
        if not (isOk code)
          then return False
          else if stdoutStr == expected
            then return True
            else do
              hPutStrLn stderr
                ("stdout mismatch: got " ++ show stdoutStr
                  ++ " want " ++ show expected)
              return False
  return (and [ok1, ok2, ok3, ok4, ok4b, ok5, ok6])

-- ---------------------------------------------------------------------------
-- * Benchmark test (100M-iteration loops: wall-clock + LoopVectorize)
-- ---------------------------------------------------------------------------

-- | NEON vector types we accept as LoopVectorize evidence in @-O2@ IR.
vecTypes :: [String]
vecTypes =
  [ "<2 x i64>", "<2 x double>"
  , "<4 x i32>", "<4 x float>"
  , "<8 x i16>", "<16 x i8>"
  ]

-- | ARM64 SIMD suffixes we accept as NEON evidence in @llc@ assembly.
neonSuffixes :: [String]
neonSuffixes = [".2d", ".4s", ".8h", ".16b", ".1d", ".2s", ".4h", ".8b"]

benchTest :: FilePath -> FilePath -> IO Bool
benchTest l21 llc = do
  let name = "loops"
      dir = tmpRoot </> name
      out = dir </> "out"
      app = dir </> "link" </> "app"
      benchDir = dir </> "bench"
      bc = out </> "Main.bc"
      optLl = benchDir </> "bench-opt.ll"
      optS = benchDir </> "bench-opt.s"
  createDirectoryIfMissing True benchDir
  bcExists <- doesFileExist bc
  appExists <- doesFileExist app
  haveInputs <- check "bench: loops .bc and linked app exist" $
    return (bcExists && appExists)
  if not haveInputs
    then return False
    else do
      t0 <- getCurrentTime
      (code, stdoutStr, _) <- runCapture app []
      t1 <- getCurrentTime
      let dtMs = realToFrac (diffUTCTime t1 t0) * 1000 :: Double
      printf "  bench wall ms: %.1f\n" dtMs
      ok1 <- check "bench: stdout matches native oracle" $
        return (isOk code && stdoutStr == loopsExpected)
      ok2 <- check "bench: opt -O2 emits textual .ll" $
        runTool (l21 </> "opt")
          ["-passes=verify,default<O2>", "-S", "-o", optLl, bc]
      ok3 <- check "bench: LoopVectorize vector type in -O2 IR" $ do
        ll <- readFile optLl
        return (any (`isInfixOf` ll) vecTypes)
      ok4 <- check "bench: loop-vectorize remarks fire" $ do
        (rcode, _out, err) <- runCapture (l21 </> "opt")
          ["-passes=default<O2>", "-pass-remarks=loop-vectorize"
          , "-disable-output", bc]
        return (isOk rcode && "vectorized loop" `isInfixOf` err)
      ok5 <- check "bench: llc compiles -O2 IR" $
        runTool llc ["-o", optS, optLl]
      ok6 <- check "bench: NEON vector instruction in llc asm" $ do
        asm <- readFile optS
        return (any (`isInfixOf` asm) neonSuffixes)
      return (and [ok1, ok2, ok3, ok4, ok5, ok6])

-- ---------------------------------------------------------------------------
-- * Nursery bump-allocator check (zero-cast inline fast path)
-- ---------------------------------------------------------------------------

-- | The bump nursery must lower to module-internal @mstg.hp@ /
-- @mstg.hp_lim@ globals, an @alwaysinline mstg.alloc@ fast path that
-- calls the @noinline mstg.allocSlow@ refiller (never @malloc@
-- per-object), with pure opaque-@ptr@ arithmetic only. This is the
-- regression that pins WO32: per-object @malloc@ must never return.
nurseryCheck :: FilePath -> FilePath -> IO Bool
nurseryCheck llvmDis bc = do
  exists <- doesFileExist bc
  haveBc <- check "nursery: scalar .bc exists" (return exists)
  if not haveBc
    then return False
    else do
      (code, ll, err) <- readProcessWithExitCode llvmDis ["-o", "-", bc] ""
      if not (isOk code)
        then do
          hPutStrLn stderr ("llvm-dis failed on " ++ bc ++ ": " ++ take 500 err)
          report "nursery: disassembles" False
        else do
          let has needle = needle `isInfixOf` ll
              allocBody = takeWhile (not . isDefine) . drop 1 . dropWhile (not . isAllocDefine) $ lines ll
              isAllocDefine l = "define " `isInfixOf` l && "@mstg.alloc(" `isInfixOf` l
              isDefine l = "define " `isInfixOf` l
              noMallocInAlloc = not (any ("@malloc" `isInfixOf`) allocBody)
              callsSlowInAlloc = any ("@mstg.allocSlow" `isInfixOf`) allocBody
          ok1 <- check "nursery: @mstg.hp global present" $
            return (has "@mstg.hp =" && has "@mstg.hp_lim =")
          ok2 <- check "nursery: mstg.alloc is alwaysinline" $
            return (hasAttrFor "mstg.alloc" "alwaysinline" (lines ll))
          ok3 <- check "nursery: mstg.allocSlow is noinline" $
            return (hasAttrFor "mstg.allocSlow" "noinline" (lines ll))
          ok4 <- check "nursery: mstg.alloc calls allocSlow, never malloc" $
            return (callsSlowInAlloc && noMallocInAlloc)
          ok5 <- check "nursery: non-inbounds speculative bump GEP in mstg.alloc + inbounds refill" $
            return (any ("getelementptr i8, ptr" `isInfixOf`) allocBody
                    && not (any ("getelementptr inbounds" `isInfixOf`) allocBody)
                    && has "getelementptr inbounds i8, ptr"
                    && has "icmp ugt ptr")
          return (and [ok1, ok2, ok3, ok4, ok5])
  where
    -- | True iff @define ... @fname(...) #n@ names a group whose
    -- @attributes #n = { ... }@ line mentions @attr@ (this is how
    -- @llvm-dis@ renders function attributes).
    hasAttrFor :: String -> String -> [String] -> Bool
    hasAttrFor fname attr lns = case [n | l <- lns, Just n <- [defineGroup l]] of
      (n : _) ->
        any (\l -> ("attributes #" ++ n ++ " =") `isPrefixOf` l && attr `isInfixOf` l) lns
      [] -> False
      where
        defineGroup l
          | "define " `isInfixOf` l && ("@" ++ fname ++ "(") `isInfixOf` l =
              case reverse (words l) of
                ("{":tok:_) -> Just (dropWhile (== '#') tok)
                _ -> Nothing
          | otherwise = Nothing

-- ---------------------------------------------------------------------------
-- * Link-unit sealing unit tests (no tools needed)
-- ---------------------------------------------------------------------------

i64Ty, i32Ty :: LlvmType
i64Ty = TyInt 64
i32Ty = TyInt 32

tinyMod :: [LlvmFunc] -> LlvmModule
tinyMod funcs = LlvmModule "" "" "test" [] [] funcs False

tinyDef :: String -> [LlvmType] -> LlvmType -> LlvmFunc
tinyDef name params ret = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCFast
  , funRetType = ret
  , funParams = map (, []) params
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just [LlvmBlock "entry" [IRet (Just (ret, ValArg 0))]]
  }

tinyMainCall :: String -> [LlvmValue] -> LlvmFunc
tinyMainCall callee args = LlvmFunc
  { funName = "main"
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = i32Ty
  , funParams = []
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just
      [ LlvmBlock "entry"
        [ ICall TailNone CCFast (TyFun i64Ty [i64Ty] False)
            (ValGlobal callee) args []
        , IRet (Just (i32Ty, ValConst (ConstInt i32Ty 0)))
        ]
      ]
  }

sealUnitTests :: IO Bool
sealUnitTests = do
  let modA = tinyMod [tinyDef "f" [i64Ty] i64Ty]
      modMainOk = tinyMod [tinyMainCall "f" [ValArg 0]]
      modMainArity = tinyMod
        [ (tinyMainCall "f" [ValArg 0, ValArg 0])
            { funBody = Just
                [ LlvmBlock "entry"
                  [ ICall TailNone CCFast (TyFun i64Ty [i64Ty, i64Ty] False)
                      (ValGlobal "f") [ValArg 0, ValArg 0] []
                  , IRet (Just (i32Ty, ValConst (ConstInt i32Ty 0)))
                  ]
                ]
            }
        ]
      modMainGhost = tinyMod [tinyMainCall "ghost" [ValArg 0]]
      modDup = tinyMod [tinyDef "dup" [i64Ty] i64Ty]
      modMainOnly = tinyMod [tinyDef "solo" [i64Ty] i64Ty]
  ok1 <- check "seal-unit: well-formed cross-module call seals" $
    return (isRight (sealLinkUnit "B"
      [LinkMember "A" modA, LinkMember "B" modMainOk]))
  ok2 <- check "seal-unit: sealed user gains the callee declaration" $
    return (case sealLinkUnit "B"
      [LinkMember "A" modA, LinkMember "B" modMainOk] of
      Right [_a, b] -> "f" `elem` map funName (modFuncs (lmModule b))
      _ -> False)
  ok3 <- check "seal-unit: arity mismatch refused" $
    return (isLeft (sealLinkUnit "B"
      [LinkMember "A" modA, LinkMember "B" modMainArity]))
  ok4 <- check "seal-unit: missing symbol refused" $
    return (isLeft (sealLinkUnit "B"
      [LinkMember "A" modA, LinkMember "B" modMainGhost]))
  ok5 <- check "seal-unit: duplicate exported definition refused" $
    return (isLeft (sealLinkUnit "B"
      [LinkMember "A" modDup
      , LinkMember "B" (tinyMod [tinyDef "dup" [i64Ty] i64Ty
                                , tinyMainCall "dup" [ValArg 0]])]))
  ok6 <- check "seal-unit: missing entry symbol refused" $
    return (isLeft (sealLinkUnit "A" [LinkMember "A" modMainOnly]))
  ok7 <- check "seal-unit: duplicate main refused" $
    return (isLeft (sealLinkUnit "A"
      [LinkMember "A" (tinyMod [tinyMainCall "f" [ValArg 0]])
      , LinkMember "B" modMainOk]))
  ok8 <- check "seal-unit: missing entry module refused" $
    return (isLeft (sealLinkUnit "Z"
      [LinkMember "A" modA, LinkMember "B" modMainOk]))
  return (and [ok1, ok2, ok3, ok4, ok5, ok6, ok7, ok8])

-- ---------------------------------------------------------------------------
-- * Monotonic-clock foreign-call unit tests (INV-QUAL-007 triad)
-- ---------------------------------------------------------------------------
--
-- See Note [Monotonic Clock Foreign Calls] in 'MstgToLlvmBitcode':
-- the exact-shape @getMonotonicNSec@ family lowers to a libc
-- @clock_gettime@-based nanosecond readout instead of refusing as
-- @foreign static calls unsupported: ...@. Pure tests (no tools).

-- | Zero-width void actual the pinned frontend emits for the clock call.
clockVoidArg :: AstArg
clockVoidArg = AstVar (AstIdent BindingEntity (Just "ghc-internal")
  (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing)

-- | Real-world state token spelling (accepted wherever @void#@ is).
clockStateArg :: AstArg
clockStateArg = AstVar (AstIdent BindingEntity (Just "ghc-internal")
  (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing)

-- | One synthetic doc whose entry closure body is a single foreign
-- operation with the given conv\/safety\/label\/function flag,
-- arguments and result reps.
clockProbeDoc :: String -> String -> String -> Bool -> [AstArg] -> [AstRep]
  -> AstDoc
clockProbeDoc conv safety label isFunc args reps = AstDoc
  "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind binder rhs]] [] [] []
  where
    binder = AstBinder
      (AstIdent BindingEntity (Just "main") (Just "Main") "v" "clockProbe"
        Nothing Nothing)
      [AstRep "word64"] (Just True)
    rhs = AstClosure "reentrant" "current" [] []
      (AstOp (ForeignStatic conv safety label isFunc) args reps Nothing)
      (Just [AstRep "word64"]) Nothing

-- | Lower the probe as the @clockProbe@ entry point.
lowerClockProbe :: AstDoc -> Either String LlvmModule
lowerClockProbe = lowerDocWith (Just "clockProbe")

-- | The lowered module declares @clock_gettime@ and calls it: both
-- the shown module and the encoded @.bc@ bytes carry the symbol
-- (the external @opt -passes=verify@ proof runs in the live legs and
-- the canonical campaign).
clockDeclPresent :: LlvmModule -> Bool
clockDeclPresent modul =
  "clock_gettime" `isInfixOf` show modul
    && "clock_gettime" `isInfixOf` show (encodeModule modul)

-- | Positive (+): every valid boundary spelling of the family lowers
-- with the @clock_gettime@ declaration present.
clockPositiveDocs :: [AstDoc]
clockPositiveDocs =
  [ clockProbeDoc "ccall" "unsafe" "getMonotonicNSec" True [clockVoidArg] [AstRep "word64"]
  , clockProbeDoc "ccall" "unsafe" "getMonotonicNSec" True [clockStateArg] [AstRep "word64"]
  , clockProbeDoc "ccall" "unsafe" "getMonotonicNSec" True [] [AstRep "word64"]
  , clockProbeDoc "ccall" "unsafe" "getMonotonicNSec" True [clockVoidArg] [AstRep "int64"]
  , clockProbeDoc "ccall" "unsafe" "clock_gettime" True [clockVoidArg] [AstRep "word64"]
  , clockProbeDoc "ccall" "unsafe" "ghcjvm_monotonic_ns" True [clockVoidArg] [AstRep "word64"]
  ]

-- | Negative (-): every out-of-contract spelling stays a loud
-- refusal, never a silent stub.
clockNegativeDocs :: [AstDoc]
clockNegativeDocs =
  [ clockProbeDoc "ccall" "unsafe" "getMonotonicNSecBogus" True [clockVoidArg] [AstRep "word64"]
  , clockProbeDoc "capi" "unsafe" "getMonotonicNSec" True [clockVoidArg] [AstRep "word64"]
  , clockProbeDoc "ccall" "safe" "getMonotonicNSec" True [clockVoidArg] [AstRep "word64"]
  , clockProbeDoc "ccall" "unsafe" "getMonotonicNSec" False [clockVoidArg] [AstRep "word64"]
  , clockProbeDoc "ccall" "unsafe" "getMonotonicNSec" True [clockVoidArg] [AstRep "double"]
  , clockProbeDoc "ccall" "unsafe" "getMonotonicNSec" True [clockVoidArg] []
  ]

clockUnitTests :: IO Bool
clockUnitTests = do
  okReg <- check "clock-unit: regression getMonotonicNSec lowers with clock_gettime decl" $
    return $ case lowerClockProbe (clockProbeDoc "ccall" "unsafe"
                "getMonotonicNSec" True [clockVoidArg] [AstRep "word64"]) of
      Right modul -> clockDeclPresent modul
      _ -> False
  okPos <- check "clock-unit: positive family spellings lower" $
    return $ all (\doc -> case lowerClockProbe doc of
      Right modul -> clockDeclPresent modul
      _ -> False) clockPositiveDocs
  okNeg <- check "clock-unit: negative spellings refused" $
    return $ all isLeft (map lowerClockProbe clockNegativeDocs)
  okTriple <- check "clock-unit: unknown triple refused" $
    return $ isLeft (lowerDocWithLayoutTarget InfoFatSlot (Just "clockProbe")
      ("wasi-unknown-unknown", "e-m:e") Map.empty Map.empty
      (clockProbeDoc "ccall" "unsafe" "getMonotonicNSec" True
        [clockVoidArg] [AstRep "word64"]))
  return (and [okReg, okPos, okNeg, okTriple])

-- ---------------------------------------------------------------------------
-- * Boxed Char-head contract unit tests (INV-QUAL-007 triad)
-- ---------------------------------------------------------------------------
--
-- See Note [CString Unpacking] in 'MstgToLlvmBitcode': every
-- base-subsystem ':' producer builds its cells through 'mstg.consChar'
-- (a genuine @C#@ box in the pointer lane, exactly what 'lowerCon'
-- builds for source applications and the unpack helpers for
-- literals), and every ':' head consumer ('mstg.putStr', the
-- 'showDouble' copy loop) forces the head box, checks the @C#@ tag,
-- and traps loudly on any other shape instead of printing a
-- fabricated byte. Pure tests (no tools): the runtime helpers emit
-- unconditionally for every document, so lowering the clock probe doc
-- pins the contract end to end.

-- | The lowered probe module (helpers emit unconditionally).
consCharProbeMod :: Either String LlvmModule
consCharProbeMod = lowerDocWith (Just "clockProbe")
  (clockProbeDoc "ccall" "unsafe" "getMonotonicNSec" True [clockVoidArg]
    [AstRep "word64"])

-- | Lowered module text plus encoded bytes (a refusal carries the
-- error instead).
consCharTexts :: Either String (String, String)
consCharTexts = case consCharProbeMod of
  Right modul -> Right (show modul, show (encodeModule modul))
  Left err -> Left err

-- | Occurrences of a needle in text.
countNeedle :: String -> String -> Int
countNeedle needle hay
  | null needle = 0
  | otherwise = go hay 0
  where
    go [] n = n
    go s@(_ : cs) n
      | needle `isPrefixOf` s = go (drop (length needle) s) (n + 1)
      | otherwise = go cs n

-- | Every conditional-branch (true-arm, false-arm) label pair in a
-- lowered module.
condBrArms :: LlvmModule -> [(String, String)]
condBrArms modul =
  [ (t, e)
  | func <- modFuncs modul
  , Just blocks <- [funBody func]
  , block <- blocks
  , ICondBr _ t e <- blockInsts block
  ]

-- | Char-tag check polarity: a @..charbad..@ label may only appear as
-- the false arm of a branch whose true arm is the matching
-- @..charok..@ label. The inverted polarity (true on @charbad@)
-- traps every valid @C#@ head at runtime -- the defect this leg
-- pins: it fails on the pre-fix emission and passes after.
charPolarityOk :: LlvmModule -> Bool
charPolarityOk modul = not (null arms) && all ok arms
  where
    arms = condBrArms modul
    ok (t, e)
      | "charbad" `isInfixOf` t || "charbad" `isInfixOf` e =
          "charok" `isInfixOf` t && "charbad" `isInfixOf` e
      | "charok" `isInfixOf` t || "charok" `isInfixOf` e = False
      | otherwise = True

-- | A zero-argument application of an unknown identifier (JSTG spells
-- a variable use in expression position as a nullary 'App').
unknownIdentDoc :: AstDoc
unknownIdentDoc = AstDoc
  "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind binder rhs]] [] [] []
  where
    binder = AstBinder
      (AstIdent BindingEntity (Just "main") (Just "Main") "v" "clockProbe"
        Nothing Nothing)
      [AstRep "lifted"] (Just True)
    rhs = AstClosure "reentrant" "current" [] []
      (AstApp (AstIdent BindingEntity (Just "evil") (Just "Evil") "v"
        "madeUp" Nothing Nothing) [])
      (Just [AstRep "lifted"]) Nothing

consCharUnitTests :: IO Bool
consCharUnitTests = do
  okReg <- check "conschar-unit: regression consChar emitted and putStr checks the Char tag" $
    return $ case consCharTexts of
      Right (text, bytes) ->
        "mstg.consChar" `isInfixOf` text
          && "put.charbad" `isInfixOf` text
          && "mstg.consChar" `isInfixOf` bytes
      _ -> False
  okPos <- check "conschar-unit: positive digit/show/tuple producers route through consChar" $
    return $ case consCharTexts of
      Right (text, _) ->
        all (`isInfixOf` text)
          [ "mstg.itos", "mstg.showWord", "mstg.showDouble"
          , "mstg.tupleGo", "mstg.putStr", "mstg.consChars"
          , "mstg.intPartPad", "mstg.zerosFill"
          , "showdbl.charbad"
          ]
          && countNeedle "mstg.consChar" text >= 9
      _ -> False
  okProto <- check "conschar-unit: positive rtsInterface pins consChar at (i64, ptr) -> ptr" $
    return $ case Map.lookup "mstg.consChar" rtsInterface of
      Just proto ->
        cfpParams proto == [TyInt 64, TyPtr]
          && cfpRet proto == TyPtr
          && not (cfpVarArgs proto)
          && cfpCC proto == CCFast
      _ -> False
  okNeg <- check "conschar-unit: negative malformed Char head fails closed" $
    return $ case consCharTexts of
      Right (text, _) ->
        "put.charbad" `isInfixOf` text
          && "showdbl.charbad" `isInfixOf` text
          && "mstg.abort" `isInfixOf` text
      _ -> False
  okAdversarial <- check "conschar-unit: negative unknown identifier refused" $
    return $ isLeft (lowerDocWith (Just "clockProbe") unknownIdentDoc)
  okPolarity <- check "conschar-unit: regression char-tag checks take the charok arm on true" $
    return $ case consCharProbeMod of
      Right modul -> charPolarityOk modul
      _ -> False
  return (and [okReg, okPos, okProto, okNeg, okAdversarial, okPolarity])

-- ---------------------------------------------------------------------------
-- * Multi-module Lib + Main ThinLTO test (live tools)
-- ---------------------------------------------------------------------------

multiLibSrc :: String
multiLibSrc = unlines
  [ "module Lib (hotAdd, unusedDead, colorCode, Color(..)) where"
  , ""
  , "data Color = Red | Green | Blue"
  , ""
  , "hotAdd :: Int -> Int -> Int"
  , "hotAdd x y = x * 3 + y * 2 + 1"
  , "{-# NOINLINE hotAdd #-}"
  , ""
  , "unusedDead :: Int -> Int"
  , "unusedDead x = x * 42 + 1"
  , ""
  , "colorCode :: Color -> Int"
  , "colorCode Red = 1"
  , "colorCode Green = 2"
  , "colorCode Blue = 3"
  ]

multiMainSrc :: String
multiMainSrc = unlines
  [ "module Main (main) where"
  , ""
  , "import Lib (colorCode, hotAdd, Color(..))"
  , ""
  , "loop :: Int -> Int -> Int"
  , "loop n acc"
  , "  | n <= 0 = acc"
  , "  | otherwise = loop (n - 1) (acc + hotAdd (n - (n `div` 1000) * 1000) 7)"
  , ""
  , "main :: IO ()"
  , "main = do"
  , "  print (loop 20000000 0)"
  , "  print (colorCode Green + colorCode Blue + colorCode Red)"
  ]

-- | True iff some line defines (not declares) the named global.
definesGlobal :: String -> String -> Bool
definesGlobal ll name = any isDef (lines ll)
  where
    isDef l = ("@" ++ name ++ " =") `isPrefixOf` dropWhile (== ' ') l
      && not ("external" `isInfixOf` l)

-- | True iff the named global appears as an @external@ declaration.
declaresGlobal :: String -> String -> Bool
declaresGlobal ll name = any isDecl (lines ll)
  where
    isDecl l = ("@" ++ name ++ " =") `isPrefixOf` dropWhile (== ' ') l
      && "external" `isInfixOf` l

multiThinLtoTest
  :: FilePath -> FilePath -> FilePath -> String -> FilePath -> FilePath
  -> Maybe FilePath
  -> IO Bool
multiThinLtoTest drv l21 l16 clang fe ghc mNm = do
  let name = "multi-thinlto"
      dir = tmpRoot </> name
      srcDir = dir </> "src"
      jstgDir = dir </> "jstg"
      feObjDir = dir </> "fe-obj"
      out = dir </> "out"
      app = dir </> "app"
      nativeApp = dir </> "native-app"
      nativeObjDir = dir </> "native-obj"
      libHs = srcDir </> "Lib.hs"
      mainHs = srcDir </> "Main.hs"
      libJson = jstgDir </> "Lib.jstg.json"
      mainJson = jstgDir </> "Main.jstg.json"
      libBc = out </> "Lib.bc"
      mainBc = out </> "Main.bc"
      libLl = dir </> "Lib.16.ll"
      mainLl = dir </> "Main.16.ll"
      modArgs =
        [ "--from-jstg-mod", "Lib=" ++ libJson
        , "--from-jstg-mod", "Main=" ++ mainJson
        , "--entry-module", "Main"
        , "--thinlto", "--info-layout=got"
        ]
  resetDir dir
  mapM_ (createDirectoryIfMissing True)
    [srcDir, jstgDir, feObjDir, out, nativeObjDir]
  writeFile libHs multiLibSrc
  writeFile mainHs multiMainSrc
  okFe <- check (name ++ ": frontend emits per-module docs") $ do
    (code, _out, err) <- readProcessWithExitCode fe
      ["--jstg-out", jstgDir, "-O2", "-no-link"
      , "-outputdir", feObjDir, "-i" ++ srcDir, libHs, mainHs] ""
    libOk <- doesFileExist libJson
    mainOk <- doesFileExist mainJson
    unless (isOk code && libOk && mainOk) $
      hPutStrLn stderr ("frontend failed:\n" ++ take 2000 err)
    return (isOk code && libOk && mainOk)
  okBc <- check (name ++ ": multi .bc gen with empty PATH") $ do
    code <- runWithEnv emptyPathEnv drv (modArgs ++ ["--out-dir", out])
    libOk <- doesFileExist libBc
    mainOk <- doesFileExist mainBc
    return (isOk code && libOk && mainOk)
  okNoLl <- check (name ++ ": zero .ll text under test dir") $ do
    files <- walkFiles dir
    return (null (filter ((== ".ll") . takeExtension) files))
  okVerify <- verifyEveryBc l21 dir
  okDis <- check (name ++ ": llvm-dis-16 both members") $ do
    ok1 <- runTool (l16 </> "llvm-dis") ["-o", libLl, libBc]
    ok2 <- runTool (l16 </> "llvm-dis") ["-o", mainLl, mainBc]
    return (ok1 && ok2)
  okCasts <- check (name ++ ": zero ptr/int casts in both members") $ do
    ok1 <- auditZeroPtrIntCasts (l16 </> "llvm-dis") libBc (name ++ "/Lib")
    ok2 <- auditZeroPtrIntCasts (l16 </> "llvm-dis") mainBc (name ++ "/Main")
    return (ok1 && ok2)
  okTables <- check (name ++ ": unified GOT tables + single nursery owner") $ do
    libExists <- doesFileExist libLl
    mainExists <- doesFileExist mainLl
    if not (libExists && mainExists)
      then return False
      else do
        lib <- readFile libLl
        entryLl <- readFile mainLl
        let entryOwnsGot = definesGlobal entryLl "__ghc_entry_got"
              && definesGlobal entryLl "__ghc_info_table"
            libDeclaresGot = declaresGlobal lib "__ghc_entry_got"
              && declaresGlobal lib "__ghc_info_table"
            entryOwnsNursery = definesGlobal entryLl "mstg.hp"
              && definesGlobal entryLl "mstg.hp_lim"
            libDeclaresNursery = declaresGlobal lib "mstg.hp"
              && declaresGlobal lib "mstg.hp_lim"
            noPrefix = not ("prefix" `isInfixOf` lib)
              && not ("prefix" `isInfixOf` entryLl)
            libKeepsDead = "unusedDead" `isInfixOf` lib
            countSub _ [] = []
            countSub needle s@(_ : rest)
              | needle `isPrefixOf` s = () : countSub needle (drop (length needle) s)
              | otherwise = countSub needle rest
            infoZeroCount =
              length
                [ ()
                | l <- lines entryLl
                , "@__ghc_info_table =" `isInfixOf` l
                , () <- countSub "{ i64 3," l
                ]
        printf "  got: entry=%s lib-decl=%s nursery: entry=%s lib-decl=%s prefix-free=%s lib-keeps-dead=%s info0-count=%d\n"
          (show entryOwnsGot) (show libDeclaresGot)
          (show entryOwnsNursery) (show libDeclaresNursery)
          (show noPrefix) (show libKeepsDead) infoZeroCount
        return (and [ entryOwnsGot, libDeclaresGot
                   , entryOwnsNursery, libDeclaresNursery
                   , noPrefix, libKeepsDead, infoZeroCount == 1 ])
  okNative <- check (name ++ ": native ghc -O2 oracle builds") $ do
    (code, _out, err) <- readProcessWithExitCode ghc
      ["-O2", "-fasm", "--make", "-outputdir", nativeObjDir
      , "-o", nativeApp, libHs, mainHs] ""
    unless (isOk code) $
      hPutStrLn stderr ("native build failed:\n" ++ take 2000 err)
    return (isOk code)
  okLink <- check
    (name ++ ": link -flto=thin -Wl,-dead_strip with minimal PATH") $ do
    code <- runWithEnv minimalPathEnv drv
      (modArgs ++ ["--out-dir", out, "--link-exe", app
                  , "--clang-bin", clang])
    appOk <- doesFileExist app
    return (isOk code && appOk)
  okStdout <- check (name ++ ": stdout matches native oracle") $ do
    appOk <- doesFileExist app
    nativeOk <- doesFileExist nativeApp
    if not (appOk && nativeOk)
      then return False
      else do
        (codeL, outL, _) <- runCapture app []
        (codeN, outN, _) <- runCapture nativeApp []
        if not (isOk codeL && isOk codeN)
          then return False
          else if outL == outN
            then return True
            else do
              hPutStrLn stderr
                ("stdout mismatch: llvm=" ++ show outL
                  ++ " native=" ++ show outN)
              return False
  okStrip <- do
    appOk <- doesFileExist app
    if not appOk
      then check (name ++ ": nm shows unused export dead-stripped")
             (return False)
      else case mNm of
        Nothing -> do
          putStrLn ("SKIP " ++ name
            ++ ": nm shows unused export dead-stripped (tool absent)")
          return True
        Just nm -> check (name ++ ": nm shows unused export dead-stripped") $ do
          (code, nmOut, _) <- runCapture nm ["-g", app]
          if not (isOk code)
            then return False
            else do
              let gone = not ("unusedDead" `isInfixOf` nmOut)
              unless gone $
                hPutStrLn stderr "unusedDead survived -dead_strip"
              return gone
  okCrossCall <- check (name ++ ": cross-module call survives frontend") $ do
    mainExists <- doesFileExist mainLl
    if not mainExists
      then return False
      else do
        entryLl <- readFile mainLl
        let calls = filter (\l -> "hotAdd" `isInfixOf` l
              && "call " `isInfixOf` l) (lines entryLl)
        printf "  cross-module hotAdd calls in Main.bc: %d\n" (length calls)
        return (not (null calls))
  okInline <- check (name ++ ": opt -O2 remarks inline hot helper") $ do
    libOk <- doesFileExist libBc
    mainOk <- doesFileExist mainBc
    if not (libOk && mainOk)
      then return False
      else do
        let merged = dir </> "merged.bc"
        (codeM, _outM, errM) <- readProcessWithExitCode (l21 </> "llvm-link")
          [libBc, mainBc, "-o", merged] ""
        if not (isOk codeM)
          then do
            hPutStrLn stderr ("llvm-link failed:\n" ++ take 2000 errM)
            return False
          else do
            (code, _out, err) <- readProcessWithExitCode (l21 </> "opt")
              ["-passes=default<O2>", "-pass-remarks=inline"
              , "-disable-output", merged] ""
            let inlinedIntoMain =
                  [ l | l <- lines err
                  , "hotAdd" `isInfixOf` l
                  , "inlined into" `isInfixOf` l
                  , "mstg.main.Main" `isInfixOf` l
                  ]
            unless (isOk code && not (null inlinedIntoMain)) $
              hPutStrLn stderr
                ("inline remarks missing:\n" ++ take 2000 err)
            return (isOk code && not (null inlinedIntoMain))
  okGone <- do
    appOk <- doesFileExist app
    if not appOk
      then check (name ++ ": nm shows hot helper inlined away")
             (return False)
      else case mNm of
        Nothing -> do
          putStrLn ("SKIP " ++ name
            ++ ": nm shows hot helper inlined away (tool absent)")
          return True
        Just nm -> check (name ++ ": nm shows hot helper inlined away") $ do
          (code, nmOut, _) <- runCapture nm ["-g", app]
          if not (isOk code)
            then return False
            else do
              let gone = not ("hotAdd" `isInfixOf` nmOut)
              unless gone $
                hPutStrLn stderr "hotAdd survived inlining + dead_strip"
              return gone
  return (and [ okFe, okBc, okNoLl, okVerify, okDis, okCasts, okTables
              , okNative, okLink, okCrossCall, okStdout, okStrip
              , okInline, okGone ])

-- ---------------------------------------------------------------------------
-- * Main
-- ---------------------------------------------------------------------------

-- | Report a resolved tool: @SKIP@ when absent (never a failure),
-- @PASS@ with the path otherwise.
reportTool :: String -> Maybe FilePath -> IO Bool
reportTool label Nothing = do
  putStrLn ("SKIP " ++ label ++ " (tool absent)")
  return True
reportTool label (Just p) = report ("tool present: " ++ label ++ " (" ++ p ++ ")") True

main :: IO ()
main = do
  args <- getArgs
  drv <- driverFromArgs args
  extra <- extraDriverArgs
  prod <- hsProducer
  mL21 <- llvm21Bin
  mL16 <- llvm16Bin
  mLlc <- llcBin
  mClang <- clangBin
  mFe <- feBin
  mGhc <- nativeGhc
  mNm <- nmBin
  createDirectoryIfMissing True tmpRoot
  okVer <- versionGateTest
  unless okVer exitFailure
  okSealUnit <- sealUnitTests
  unless okSealUnit exitFailure
  okClock <- clockUnitTests
  unless okClock exitFailure
  okConsChar <- consCharUnitTests
  unless okConsChar exitFailure
  prodOk <- case prod of
    (bin : _) -> requireFile "hs producer" bin
    [] -> report "hs producer present" False
  drvOk <- requireFile "mstg-llvm-driver" drv
  _ <- reportTool "llvm-bcanalyzer/opt/llvm-dis/llvm-link (21)"
    (fmap (</> "llvm-bcanalyzer") mL21)
  _ <- reportTool "llvm-dis (16)" (fmap (</> "llvm-dis") mL16)
  _ <- reportTool "llc (21)" mLlc
  _ <- reportTool "clang" mClang
  _ <- reportTool "frontend" mFe
  _ <- reportTool "native ghc oracle" mGhc
  _ <- reportTool "nm" mNm
  let toolsOkAll = prodOk && drvOk
  unless toolsOkAll exitFailure
  (okScalar, okLoops, okAdt, okUnboxed, okSharing, okBench, okNursery, okMulti) <-
    case (mL21, mL16, mLlc, mClang, mFe, mGhc) of
      (Just l21, Just l16, Just llc, Just clang, Just fe, Just ghc) -> do
        okScalar <- differentialTest drv extra prod l21 l16 clang
          "scalar" "Main.hs" scalarSrc scalarExpected
        okLoops <- differentialTest drv extra prod l21 l16 clang
          "loops" "Main.hs" loopsSrc loopsExpected
        okAdt <- differentialTest drv extra prod l21 l16 clang
          "adt" "Main.hs" adtSrc adtExpected
        okUnboxed <- differentialTest drv extra prod l21 l16 clang
          "unboxed" "Main.hs" unboxedSrc unboxedExpected
        okSharing <- differentialTest drv extra prod l21 l16 clang
          "sharing" "Main.hs" sharingSrc sharingExpected
        okBench <- benchTest l21 llc
        okNursery <- nurseryCheck (l16 </> "llvm-dis")
          (tmpRoot </> "scalar" </> "out" </> "Main.bc")
        okMulti <- multiThinLtoTest drv l21 l16 clang fe ghc mNm
        return (okScalar, okLoops, okAdt, okUnboxed, okSharing
               , okBench, okNursery, okMulti)
      _ -> do
        putStrLn "SKIP differential/bench/nursery/multi suites (tool absent)"
        return (True, True, True, True, True, True, True, True)
  let ok = and [okVer, okSealUnit, okClock, okScalar, okLoops, okAdt, okUnboxed, okSharing, okBench, okNursery, okMulti]
  _ <- report "OVERALL" ok
  if ok
    then exitSuccess
    else exitFailure
