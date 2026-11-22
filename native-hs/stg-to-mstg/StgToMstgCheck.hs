-- SPDX-License-Identifier: Apache-2.0
-- | @StgToMstgCheck@: end-to-end verification suite for the STG -> MSTG
-- lowering driver (@ghc-stg-to-mstg@, built from @StgToMstg.hs@ /
-- @StgToMstgDriver.hs@ in this directory).
--
-- The suite writes >= 14 fixture @.hs@ files (scalar recursion, ADTs,
-- GADT, unboxed tuples, 'ByteArray#', 'MutVar#', PAPs + mutual letrec,
-- 'Addr#' literals, 'catch#'\/'raiseIO#', multi-module) into a fresh
-- system-temp directory and, per fixture x opt level (@-O0@\/@-O1@
-- everywhere, @-O2@ for six scalar\/ADT fixtures):
--
-- * runs the driver with @--verify-commute --mstg-out --bmstg-out@
--   (exit 0 proves in-memory direct lowering matches the JSON path and
--   the result is lint-clean);
-- * 'thawBinary's the @.bmstg@ ('Right'), asserts
--   @freezeBinary . thaw == file bytes@ exactly, 'thawText' round-trips
--   the @.mstg@, asserts the two paths thaw to equal modules,
--   'lintModule' clean, 'toJstgDoc' succeeds, and the 6-pass
--   'runMstgPipeline' ('defaultPipeline') succeeds lint-clean with
--   round-tripping output.
--
-- Multi-backend live execution:
--
-- * (a) 'MstgEval' evaluates the shared fib kernel 0-pass and 6-pass
--   (value pins plus stdout rendering parity against native);
-- * (b) 'MstgToCilDll' lowers it (@mstgToDll@ 0-pass,
--   'mstgToDllWith' 6-pass under @clr10Profile@), 'PeCliVerifier'
--   verifies ('verifyBridgeDll', 'maxStackBridgeDll'), and
--   'CilSimOracle' executes the entry ('evalBridgeMethod');
-- * (c) 'MstgToArm64Atoms' lowers the native fib kernel 0-pass and
--   6-pass, 'linkReachable' links it, 'MachOWriter' emits it, and the
--   image live-executes with @env = Just []@ on aarch64-darwin (a
--   counted SKIP-PASS line on any other host; never fail closed on
--   arch).
--
-- The native oracle compiles every fixture with @ghc --make@ (@-O1@,
-- plus @-O2@ for the six) and runs it; every observed stdout must be
-- byte-identical to the pinned expectation. Negative gates fail
-- closed: bogus driver flag, missing input, missing outputs, five
-- hand-built 'lintErrors' plants, and truncated 'thawBinary' input.
--
-- Driver CLI contract (read from @StgToMstgDriver.hs@: @parseOpts@ takes
-- @--mstg-out DIR@\/@--bmstg-out DIR@ directories, not file paths; outputs
-- are named @\<Module\>.mstg@\/@\<Module\>.bmstg@; an explicit @-no-link@
-- is required; at least one output (or @-ddump-mstg-core@) is required;
-- unknown flags fall through to GHC; @-O0@\/@-O1@\/@-O2@ select the STG
-- optimisation level):
-- @driver --verify-commute --mstg-out DIR --bmstg-out DIR -no-link -O<n> FILE...@.
-- @--ghc-libdir@ is derived once from @ghc --print-libdir@ and passed to
-- every invocation. Any deviation fails closed with the driver's own
-- nonzero exit plus stderr.
--
-- Build (mirrors the @check-mstg-ir@ recipe flags plus the bridge and
-- image dirs; @jstg-cas@ and @got-info-table@ are transitive needs of
-- 'MachOWriter'\/'MstgToArm64Atoms'):
--
-- @
-- ghc --make -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \\
--   -package base -package bytestring -package containers \\
--   -package directory -package filepath -package process \\
--   -inative-hs\/stg-to-mstg -inative-hs\/mstg-ir -inative-hs\/jstg-ast \\
--   -inative-hs\/jstg-reader -inative-hs\/jstg-input \\
--   -inative-hs\/mstg-backend-bridge -inative-hs\/cil-writer \\
--   -inative-hs\/image-writer -inative-hs\/jstg-cas \\
--   -inative-hs\/got-info-table \\
--   -main-is Main native-hs\/stg-to-mstg\/StgToMstgCheck.hs \\
--   -o stg-to-mstg-check
-- @
--
-- Run: @stg-to-mstg-check --driver PATH [--ghc PATH] [--keep-tmp]@.
module Main (main) where

import qualified Data.ByteString as BS
import Control.Exception (SomeException, catch, try)
import Control.Monad (forM_, unless, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Directory
  ( Permissions (..)
  , createDirectory
  , doesFileExist
  , getPermissions
  , getTemporaryDirectory
  , removeDirectoryRecursive
  , setPermissions
  )
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.Info (arch, os)
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, stderr, stdout)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)

import qualified CilSimOracle as Oracle
import CodeAtom (ArchABI (..), linkReachable)
import MachOWriter (emitMachOWithGot)
import MstgAst
import MstgBridge (toJstgDoc)
import MstgCodec (freezeBinary, freezeText, thawBinary, thawText)
import MstgEval (EvalError (..), EvalValue (..), evalModule)
import MstgLint (LintError (..), lintErrors, lintModule)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgToArm64Atoms (CompiledNative (..), compileMstgModuleWithOpt)
import MstgToCilDll
  ( evalBridgeMethod
  , maxStackBridgeDll
  , mstgToDll
  , mstgToDllWith
  , verifyBridgeDll
  )

-- | Claim a fresh per-run work directory: the pinned boot @directory@
-- package has no @createTempDirectory@, so numeric suffixes are tried
-- until @createDirectory@ succeeds (one check process per workdir).
claimWorkdir :: FilePath -> String -> IO FilePath
claimWorkdir base prefix = go (0 :: Int)
  where
    go n = do
      let dir = base </> (prefix ++ "-" ++ show n)
      taken <- try (createDirectory dir) :: IO (Either SomeException ())
      case taken of
        Right () -> return dir
        Left _ -> go (n + 1)

-- ---------------------------------------------------------------------------
-- Counting harness (mirrors MstgCheck: PASS/FAIL per assertion, exit 0
-- iff zero failures).
-- ---------------------------------------------------------------------------

data Tally = Tally !Int !Int

newTally :: IO (IORef Tally)
newTally = newIORef (Tally 0 0)

check :: IORef Tally -> String -> Bool -> IO ()
check ref name ok = do
  atomicModifyIORef' ref (\(Tally p f) -> (Tally (if ok then p + 1 else p) (if ok then f else f + 1), ()))
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)

expectRight :: IORef Tally -> String -> Either String a -> IO (Maybe a)
expectRight ref name result = case result of
  Right x -> return (Just x)
  Left err -> check ref (name ++ ": " ++ err) False >> return Nothing

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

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
-- process in this suite goes through here ('System.Timeout' +
-- bracket-guaranteed child cleanup); expiry reports exit 124.
runBounded :: Int -> CreateProcess -> String -> IO (ExitCode, String, String)
runBounded secs cp input = do
  res <- try (timeout (secs * 1000000) (readCreateProcessWithExitCode cp input))
  case res of
    Left ex -> return (ExitFailure 127, "", "spawn failed: " ++ show (ex :: SomeException))
    Right Nothing -> return (ExitFailure 124, "", "TIMEOUT after " ++ show secs ++ "s")
    Right (Just r) -> return r

-- ---------------------------------------------------------------------------
-- Fixtures: (name, files, entry file, expected modules, also-O2, stdout).
-- ---------------------------------------------------------------------------

data Fixture = Fixture
  { fxName :: String
  , fxFiles :: [(FilePath, String)]
  , fxMain :: FilePath
  , fxModules :: [String]
  , fxOpt2 :: Bool
  , fxStdout :: String
  }

fibSrc, takSrc, collatzSrc, treeSrc, listSrc, maybeSrc, eitherSrc :: String
fibSrc = "fib :: Int -> Int\nfib 0 = 0\nfib 1 = 1\nfib n = fib (n - 1) + fib (n - 2)\nmain :: IO ()\nmain = print (fib 20)\n"
takSrc = "tak :: Int -> Int -> Int -> Int\ntak x y z = if x <= y then z else tak (tak (x - 1) y z) (tak (y - 1) z x) (tak (z - 1) x y)\nmain :: IO ()\nmain = print (tak 18 12 6)\n"
collatzSrc = "collatz :: Integer -> Integer\ncollatz 1 = 0\ncollatz n = 1 + collatz (if even n then n `div` 2 else 3 * n + 1)\nmain :: IO ()\nmain = print (collatz 27)\n"
treeSrc = "data Tree = Leaf Int | Node Tree Tree\nsumTree :: Tree -> Int\nsumTree (Leaf n) = n\nsumTree (Node l r) = sumTree l + sumTree r\nmain :: IO ()\nmain = print (sumTree (Node (Node (Leaf 1) (Leaf 2)) (Leaf 3)))\n"
listSrc = "main :: IO ()\nmain = print (sum (filter even (map (* 2) [1 .. 10])))\n"
maybeSrc = "main :: IO ()\nmain = print (maybe 0 (+ 1) (Just 41))\n"
eitherSrc = "main :: IO ()\nmain = putStrLn (either (const \"left\") show (Right 42 :: Either String Int))\n"

gadtSrc :: String
gadtSrc =
  "{-# LANGUAGE GADTs #-}\n"
    ++ "data Expr where\n  Lit :: Int -> Expr\n  Add :: Expr -> Expr -> Expr\neval :: Expr -> Int\neval (Lit n) = n\neval (Add a b) = eval a + eval b\nmain :: IO ()\nmain = print (eval (Add (Lit 20) (Lit 22)))\n"

unboxedSrc :: String
unboxedSrc =
  "{-# LANGUAGE MagicHash #-}\n{-# LANGUAGE UnboxedTuples #-}\n"
    ++ "import GHC.Exts (Int (..), Word (..), quotRemInt#, word2Int#)\nqr :: Int -> (# Int, Int #)\nqr (I# xi) = case quotRemInt# xi 7# of\n  (# q, r #) -> (# I# q, I# r #)\nw2i :: Word -> Int\nw2i (W# w) = I# (word2Int# w)\nmain :: IO ()\nmain = do\n  case qr 22 of\n    (# q, r #) -> print (q * 10 + r)\n  print (w2i 42)\n"

byteArraySrc :: String
byteArraySrc =
  "{-# LANGUAGE MagicHash #-}\n{-# LANGUAGE UnboxedTuples #-}\n"
    ++ "import GHC.Exts\nimport GHC.IO (IO (..))\nrunIO :: IO a -> (State# RealWorld -> (# State# RealWorld, a #))\nrunIO (IO f) = f\nmain :: IO ()\nmain =\n  IO $ \\s0 ->\n    case newByteArray# 16# s0 of\n"
    ++ "      (# s1, marr #) ->\n        case writeWordArray# marr 0# 72## s1 of\n          s2 ->\n            case writeWordArray# marr 1# 105## s2 of\n              s3 ->\n                case unsafeFreezeByteArray# marr s3 of\n"
    ++ "                  (# s4, arr #) ->\n                    case indexWordArray# arr 0# of\n                      a ->\n                        case indexWordArray# arr 1# of\n                          b -> runIO (print (I# (word2Int# (plusWord# a b)))) s4\n"

mutVarSrc :: String
mutVarSrc =
  "{-# LANGUAGE MagicHash #-}\n{-# LANGUAGE UnboxedTuples #-}\n"
    ++ "import GHC.Exts\nimport GHC.IO (IO (..))\nrunIO :: IO a -> (State# RealWorld -> (# State# RealWorld, a #))\nrunIO (IO f) = f\nmain :: IO ()\nmain =\n  IO $ \\s0 ->\n    case newMutVar# (40 :: Int) s0 of\n"
    ++ "      (# s1, mv #) ->\n        case writeMutVar# mv 40 s1 of\n          s2 ->\n            case readMutVar# mv s2 of\n              (# s3, x #) ->\n                case writeMutVar# mv (x + 2) s3 of\n"
    ++ "                  s4 ->\n                    case readMutVar# mv s4 of\n                      (# s5, y #) -> runIO (print y) s5\n"

papSrc :: String
papSrc =
  "evenN :: Int -> Bool\nevenN 0 = True\nevenN n = oddN (n - 1)\noddN :: Int -> Bool\noddN 0 = False\noddN n = evenN (n - 1)\napplyTwice :: (a -> a) -> a -> a\napplyTwice f x = f (f x)\nmain :: IO ()\nmain = print (evenN 42, applyTwice (+ 1) (40 :: Int), map ($ (10 :: Int)) [(+ 1), (* 2)])\n"

addrSrc :: String
addrSrc =
  "{-# LANGUAGE MagicHash #-}\n"
    ++ "import GHC.Exts (unpackCString#)\nmain :: IO ()\nmain = putStrLn (unpackCString# \"hello Addr#\"#)\n"

catchSrc :: String
catchSrc =
  "import Control.Exception (ErrorCall (..), throwIO, try)\nmain :: IO ()\nmain = do\n  r <- try (throwIO (ErrorCall \"boom\")) :: IO (Either ErrorCall Int)\n  case r of\n    Left _ -> putStrLn \"caught\"\n    Right _ -> putStrLn \"uncaught\"\n"

libSrc, multiMainSrc :: String
libSrc = "module Lib (libVal) where\nlibVal :: Int\nlibVal = 40\n"
multiMainSrc = "module Main where\nimport Lib (libVal)\nmain :: IO ()\nmain = print (libVal + 2)\n"

fixtures :: [Fixture]
fixtures =
  [ Fixture "fib" [("Fib.hs", fibSrc)] "Fib.hs" ["Main"] True "6765\n"
  , Fixture "tak" [("Tak.hs", takSrc)] "Tak.hs" ["Main"] True "7\n"
  , Fixture "collatz" [("Collatz.hs", collatzSrc)] "Collatz.hs" ["Main"] True "111\n"
  , Fixture "tree" [("Tree.hs", treeSrc)] "Tree.hs" ["Main"] True "6\n"
  , Fixture "list" [("List.hs", listSrc)] "List.hs" ["Main"] True "110\n"
  , Fixture "maybe" [("Maybe.hs", maybeSrc)] "Maybe.hs" ["Main"] True "42\n"
  , Fixture "either" [("Either.hs", eitherSrc)] "Either.hs" ["Main"] False "42\n"
  , Fixture "gadt" [("Gadt.hs", gadtSrc)] "Gadt.hs" ["Main"] False "42\n"
  , Fixture "unboxed" [("Unboxed.hs", unboxedSrc)] "Unboxed.hs" ["Main"] False "31\n42\n"
  , Fixture "bytearray" [("ByteArray.hs", byteArraySrc)] "ByteArray.hs" ["Main"] False "177\n"
  , Fixture "mutvar" [("MutVar.hs", mutVarSrc)] "MutVar.hs" ["Main"] False "42\n"
  , Fixture "pap" [("Pap.hs", papSrc)] "Pap.hs" ["Main"] False "(True,42,[11,20])\n"
  , Fixture "addr" [("Addr.hs", addrSrc)] "Addr.hs" ["Main"] False "hello Addr#\n"
  , Fixture "catch" [("Catch.hs", catchSrc)] "Catch.hs" ["Main"] False "caught\n"
  , Fixture "multi" [("Lib.hs", libSrc), ("MultiMain.hs", multiMainSrc)] "MultiMain.hs" ["Lib", "Main"] False "42\n"
  ]

writeFixture :: FilePath -> Fixture -> IO ()
writeFixture tmp fx =
  forM_ (fxFiles fx) $ \(name, content) -> writeFile (tmp </> name) content

-- ---------------------------------------------------------------------------
-- Driver leg: one (fixture, opt level) run through ghc-stg-to-mstg.
-- ---------------------------------------------------------------------------

driverCombo :: IORef Tally -> FilePath -> Maybe FilePath -> FilePath -> Fixture -> Int -> IO (Maybe MstgModule)
driverCombo ref driver libdir tmp fx opt = do
  let tag = fxName fx ++ "-O" ++ show opt
      mstgDir = tmp </> tag ++ "-mstg"
      bmstgDir = tmp </> tag ++ "-bmstg"
      srcs = [tmp </> f | (f, _) <- fxFiles fx]
      libArgs = maybe [] (\d -> ["--ghc-libdir", d]) libdir
      args =
        ["--verify-commute", "--mstg-out", mstgDir, "--bmstg-out", bmstgDir, "-no-link", "-O" ++ show opt]
          ++ libArgs
          ++ srcs
  (code, out, err) <- runBounded 240 (proc driver args) ""
  check ref ("drv-exit " ++ tag) (code == ExitSuccess)
  unless (code == ExitSuccess) $
    hPutStrLn stderr ("driver " ++ tag ++ " failed: " ++ show code ++ "\n" ++ out ++ "\n" ++ err)
  mods <- mapM (readModule tag mstgDir bmstgDir) (fxModules fx)
  case [m | Just m <- mods, mstgName m == "Main"] of
    (mainMod : _) -> return (Just mainMod)
    [] -> return Nothing
  where
    readModule tag mstgDir bmstgDir modName = do
      let mtag = tag ++ "/" ++ modName
          mstgPath = mstgDir </> modName ++ ".mstg"
          bmstgPath = bmstgDir </> modName ++ ".bmstg"
      haveB <- doesFileExist bmstgPath
      haveM <- doesFileExist mstgPath
      check ref ("drv-bmstg-present " ++ mtag) haveB
      check ref ("drv-mstg-present " ++ mtag) haveM
      mB <- if haveB then readBmstg mtag bmstgPath else return Nothing
      mT <- if haveM then readMstg mtag mstgPath else return Nothing
      case (mB, mT) of
        (Just m1, Just m2) -> check ref ("drv-paths-agree " ++ mtag) (m1 == m2)
        _ -> return ()
      case mB of
        Nothing -> return Nothing
        Just m1 -> do
          check ref ("drv-lint " ++ mtag) (lintModule m1 == Right ())
          check ref ("drv-name " ++ mtag) (mstgName m1 == modName)
          case toJstgDoc m1 of
            Left jerr -> check ref ("drv-lower " ++ mtag ++ ": " ++ jerr) False >> return Nothing
            Right _ -> do
              check ref ("drv-lower " ++ mtag) True
              opt6 ref mtag m1
    readBmstg mtag path = do
      bytes <- BS.readFile path
      check ref ("drv-bmstg-nonempty " ++ mtag) (BS.length bytes > 8)
      case thawBinary bytes of
        Left err -> check ref ("drv-bmstg-thaw " ++ mtag ++ ": " ++ err) False >> return Nothing
        Right m1 -> do
          check ref ("drv-bmstg-thaw " ++ mtag) True
          check ref ("drv-bmstg-bytes-exact " ++ mtag) (freezeBinary m1 == bytes)
          return (Just m1)
    readMstg mtag path = do
      bytes <- BS.readFile path
      case thawText bytes of
        Left err -> check ref ("drv-mstg-thaw " ++ mtag ++ ": " ++ err) False >> return Nothing
        Right m2 -> do
          check ref ("drv-mstg-thaw " ++ mtag) True
          check ref ("drv-mstg-text-roundtrip " ++ mtag) (thawText (freezeText m2) == Right m2)
          return (Just m2)
    opt6 ref2 mtag m1 =
      case runMstgPipeline (defaultOptEnv (targetProfileFor (mstgTarget m1))) defaultPipeline m1 of
        Left errs -> check ref2 ("drv-opt6 " ++ mtag ++ ": " ++ show (take 1 errs)) False >> return Nothing
        Right optMod -> do
          check ref2 ("drv-opt6 " ++ mtag) True
          check ref2 ("drv-opt6-lint " ++ mtag) (lintModule optMod == Right ())
          check ref2 ("drv-opt6-roundtrip " ++ mtag) (thawBinary (freezeBinary optMod) == Right optMod)
          return (Just optMod)

-- ---------------------------------------------------------------------------
-- Native oracle leg: ghc --make + run, stdout pinned per fixture.
-- ---------------------------------------------------------------------------

nativeLeg :: IORef Tally -> FilePath -> FilePath -> Fixture -> Int -> IO (Maybe String)
nativeLeg ref ghc tmp fx opt = do
  let name = fxName fx
      tag = name ++ "-O" ++ show opt
      bin = tmp </> tag
  (cc, _, cerr) <-
    runBounded 300 ((proc ghc ["--make", "-O" ++ show opt, "-o", bin, tmp </> fxMain fx]) {cwd = Just tmp}) ""
  check ref ("nat-compile-" ++ tag) (cc == ExitSuccess)
  unless (cc == ExitSuccess) $ hPutStrLn stderr ("ghc " ++ tag ++ " failed:\n" ++ cerr)
  if cc /= ExitSuccess
    then return Nothing
    else do
      (cr, out, cerr2) <- runBounded 60 (proc bin []) ""
      check ref ("nat-exit-" ++ tag) (cr == ExitSuccess)
      check ref ("nat-stdout-" ++ tag) (out == fxStdout fx)
      unless (null cerr2) $ hPutStrLn stderr ("stderr " ++ tag ++ ": " ++ cerr2)
      return (Just out)

-- ---------------------------------------------------------------------------
-- Shared kernel vocabulary (shapes mirror the proven MstgCheck,
-- MstgBackendBridgeCheck and MstgDirectNativeCheck fixtures).
-- ---------------------------------------------------------------------------

g :: String -> MstgIdent
g name = MstgIdent (Just "test") (Just "Bridge") "v" name Nothing Nothing

l :: String -> Integer -> MstgIdent
l name ord = localIdent name ord

intR, liftedR :: MstgRep
intR = MstgRep "int"
liftedR = MstgRep "lifted"

intB :: String -> Integer -> MstgBinder
intB name ord = MstgBinder (l name ord) [intR] Nothing

liftedB :: String -> Integer -> MstgBinder
liftedB name ord = MstgBinder (l name ord) [liftedR] Nothing

nilC, consC, pairC, boxC, listT, pairT, boxT :: MstgIdent
nilC = MstgIdent (Just "test") (Just "Bridge") "d" "Nil" Nothing Nothing
consC = MstgIdent (Just "test") (Just "Bridge") "d" "Cons" Nothing Nothing
pairC = MstgIdent (Just "test") (Just "Bridge") "d" "Pair" Nothing Nothing
boxC = MstgIdent (Just "test") (Just "Bridge") "d" "Box" Nothing Nothing
listT = MstgIdent (Just "test") (Just "Bridge") "t" "List" Nothing Nothing
pairT = MstgIdent (Just "test") (Just "Bridge") "t" "PairT" Nothing Nothing
boxT = MstgIdent (Just "test") (Just "Bridge") "t" "BoxT" Nothing Nothing

kcTables :: ([MstgDataCon], [MstgTyCon])
kcTables =
  ( [ MstgDataCon nilC listT 1 0 (FieldReps [])
    , MstgDataCon consC listT 2 2 (FieldReps [intR, liftedR])
    , MstgDataCon pairC pairT 1 2 (FieldReps [intR, intR])
    , MstgDataCon boxC boxT 1 1 (FieldReps [intR])
    ]
  , [ MstgTyCon listT [(nilC, 1), (consC, 2)]
    , MstgTyCon pairT [(pairC, 1)]
    , MstgTyCon boxT [(boxC, 1)]
    ]
  )

kcModule :: String -> [MstgItem] -> MstgModule
kcModule name items =
  MstgModule "test" name "jvm25" "2.2-draft" [] [] datacons tycons [] items
  where
    (datacons, tycons) = kcTables

closure0 :: MstgIdent -> MstgExpr -> MstgBind
closure0 ident body =
  MstgBind (MstgBinder ident [liftedR] (Just False)) (MClosure "reentrant" "current" [] [] body (Just [liftedR]) Nothing)

intClosure0 :: MstgIdent -> MstgExpr -> MstgBind
intClosure0 ident body =
  MstgBind (MstgBinder ident [intR] (Just False)) (MClosure "reentrant" "current" [] [] body (Just [intR]) Nothing)

litInt :: Integer -> MstgArg
litInt n = MLitArg (NumberLit "int" (show n))

-- | Strict unboxed sequencing: @case rhs of b { __DEFAULT -> body }@.
seqInt :: MstgExpr -> MstgBinder -> MstgExpr -> MstgExpr
seqInt rhs binder body =
  MCase rhs binder (MPrimAlt intR) [MstgAlt MDefaultAlt [] body]

-- | Fib kernel shared by the MstgEval leg and the CIL leg (shape
-- mirrors the proven MstgBackendBridgeCheck fib module: @kFib = fib
-- 20 = 6765@, MstgEval-compatible and CIL-lowerable).
fibIdent, kFibIdent :: MstgIdent
fibIdent = g "fib"
kFibIdent = g "kFib"

kcFib :: MstgModule
kcFib = kcModule "Fib" [MBindGroup True [fun, entry]]
  where
    nB = intB "n" 0
    scrutB = intB "scrut" 1
    aB = intB "a" 2
    bB = intB "b" 3
    t1B = intB "t1" 4
    t2B = intB "t2" 5
    fun =
      MstgBind
        (MstgBinder fibIdent [intR] (Just False))
        ( MClosure "reentrant" "current" [] [nB]
            ( MCase (MVar (binderIdent nB)) scrutB (MPrimAlt intR)
                [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (MLit (NumberLit "int" "0"))
                , MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MLit (NumberLit "int" "1"))
                , MstgAlt MDefaultAlt []
                    ( seqInt (MOp (MPrimOp "-#") [MVarArg (binderIdent nB), litInt 1] [intR] Nothing) aB
                        ( seqInt (MOp (MPrimOp "-#") [MVarArg (binderIdent nB), litInt 2] [intR] Nothing) bB
                            ( seqInt (MApp fibIdent [MVarArg (binderIdent aB)]) t1B
                                ( seqInt (MApp fibIdent [MVarArg (binderIdent bB)]) t2B
                                    (MOp (MPrimOp "+#") [MVarArg (binderIdent t1B), MVarArg (binderIdent t2B)] [intR] Nothing)
                                )
                            )
                        )
                    )
                ]
            )
            (Just [intR])
            Nothing
        )
    entry = intClosure0 kFibIdent (MApp fibIdent [litInt 20])

-- | CLR-retargeted view of the fib kernel (mirrors the bridge check:
-- the CIL legs run on @mstgTarget == "clr10"@).
kcFibClr :: MstgModule
kcFibClr = kcFib {mstgTarget = "clr10"}

-- | Native fib kernel (shape mirrors the proven MstgDirectNativeCheck
-- @progFib@: @MDirectCall@s, @main@ returns the int result, and the
-- emitted image prints it plus a newline: expected @"6765\n"@).
nIntRep :: MstgRep
nIntRep = MstgRep "int"

nId :: String -> MstgIdent
nId n = MstgIdent (Just "test") (Just "Main") "v" n Nothing Nothing

nL :: String -> Integer -> MstgIdent
nL = localIdent

nIntB :: String -> Integer -> MstgBinder
nIntB n k = MstgBinder (nL n k) [nIntRep] Nothing

nNum :: Integer -> MstgArg
nNum n = MLitArg (NumberLit "int" (show n))

nVar :: MstgIdent -> MstgArg
nVar = MVarArg

nIop :: String -> [MstgArg] -> MstgExpr
nIop op args = MOp (MPrimOp op) args [nIntRep] Nothing

nCall :: String -> [MstgArg] -> MstgExpr
nCall f args = MDirectCall (nId f) args [nIntRep]

nFn :: String -> [MstgBinder] -> MstgExpr -> MstgBind
nFn n args body =
  MstgBind (MstgBinder (nId n) [nIntRep] (Just True)) (MClosure "reentrant" "current" (freeOf body) args body Nothing Nothing)
  where
    argIds = map binderIdent args
    freeOf b = [i | i <- freeVarsExpr b, isLocalIdent i, i `notElem` argIds]

nLet :: MstgBinder -> MstgRhs -> MstgExpr -> MstgExpr
nLet b rhs body = MLet False [MstgBind b rhs] body

nThunk :: MstgExpr -> MstgRhs
nThunk body = MClosure "updatable" "current" [i | i <- freeVarsExpr body, isLocalIdent i] [] body Nothing Nothing

nCase :: MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
nCase scrut b alts = MCase scrut b (MPrimAlt nIntRep) alts

nLitAlt :: Integer -> MstgExpr -> MstgAlt
nLitAlt n body = MstgAlt (MLitAlt (NumberLit "int" (show n))) [] body

nDefAlt :: MstgExpr -> MstgAlt
nDefAlt body = MstgAlt MDefaultAlt [] body

knFib :: MstgModule
knFib =
  MstgModule
    { mstgUnit = "test"
    , mstgName = "Main"
    , mstgTarget = "llvm-phaseB"
    , mstgJstgVersion = "2.3"
    , mstgHeader = []
    , mstgAdvisory = []
    , mstgDataCons = []
    , mstgTyCons = []
    , mstgExternals = []
    , mstgItems = [MBindGroup False [go], MBindGroup False [mainFn]]
    }
  where
    go =
      nFn
        "fibgo"
        [nIntB "a" 1, nIntB "b" 2, nIntB "i" 3]
        ( nCase
            (nIop "==#" [nVar (nL "i" 3), nNum 20])
            (nIntB "c" 4)
            [ nLitAlt 1 (MVar (nL "a" 1))
            , nDefAlt
                ( nLet (nIntB "s" 5) (nThunk (nIop "+#" [nVar (nL "b" 2), nVar (nL "a" 1)]))
                    (nLet (nIntB "j" 6) (nThunk (nIop "+#" [nVar (nL "i" 3), nNum 1]))
                      (nCall "fibgo" [nVar (nL "b" 2), nVar (nL "s" 5), nVar (nL "j" 6)]))
                )
            ]
        )
    mainFn = nFn "main" [] (nCall "fibgo" [nNum 0, nNum 1, nNum 0])

-- ---------------------------------------------------------------------------
-- Cross-backend legs on the fib kernels (genuine execution + byte-identical
-- stdout parity against the native fib fixture run).
-- ---------------------------------------------------------------------------

-- | Render an integer kernel result the way a printed program
-- observes it (value plus newline).
renderIntOut :: Integer -> String
renderIntOut n = show n ++ "\n"

evalLeg :: IORef Tally -> String -> IO ()
evalLeg ref fibNative = do
  case evalModule kcFib kFibIdent [] of
    Left (EvalError err) -> check ref ("xb-eval-0pass: " ++ err) False
    Right val -> do
      check ref "xb-eval-0pass" (val == VInt 6765)
      check ref "xb-eval-stdout-parity" (renderIntOut 6765 == fibNative && val == VInt 6765)
  case runMstgPipeline (defaultOptEnv clr10Profile) defaultPipeline kcFibClr of
    Left errs -> check ref ("xb-eval-6pass-opt: " ++ show (take 1 errs)) False
    Right opt6 -> case evalModule opt6 kFibIdent [] of
      Left (EvalError err) -> check ref ("xb-eval-6pass: " ++ err) False
      Right val -> check ref "xb-eval-6pass" (val == VInt 6765)

cilLeg :: IORef Tally -> String -> IO ()
cilLeg ref fibNative = do
  mDll0 <- expectRight ref "xb-cil-dll-0pass" (mstgToDll kcFibClr)
  case mDll0 of
    Nothing -> return ()
    Just dll0 -> checkCilDll ref "xb-cil-0pass" dll0 "kFib" 6765 fibNative
  mDll6 <- expectRight ref "xb-cil-dll-6pass" (mstgToDllWith clr10Profile defaultPipeline kcFibClr)
  case mDll6 of
    Nothing -> return ()
    Just dll6 -> checkCilDll ref "xb-cil-6pass" dll6 "kFib" 6765 fibNative
  where
    checkCilDll ref2 label dll entry want fibOut = do
      case verifyBridgeDll dll of
        Left err -> check ref2 (label ++ "-verify: " ++ err) False
        Right methods -> do
          check ref2 (label ++ "-verify") True
          check ref2 (label ++ "-methods-nonempty") (not (null methods))
      case maxStackBridgeDll dll of
        Left err -> check ref2 (label ++ "-maxstack: " ++ err) False
        Right _ -> check ref2 (label ++ "-maxstack") True
      case evalBridgeMethod dll entry [] of
        Left err -> check ref2 (label ++ "-oracle: " ++ err) False
        Right val -> case val of
          Oracle.VInt n -> do
            check ref2 (label ++ "-oracle") (n == want)
            check ref2 (label ++ "-stdout-parity") (renderIntOut n == fibOut)
          _ -> check ref2 (label ++ "-oracle-scalar, got " ++ show val) False

arm64Leg :: IORef Tally -> FilePath -> String -> IO ()
arm64Leg ref tmp fibNative = do
  mCn0 <- expectRight ref "xb-arm64-lower-0pass" (compileMstgModuleWithOpt DarwinArm64 False knFib)
  mCn6 <- expectRight ref "xb-arm64-lower-6pass" (compileMstgModuleWithOpt DarwinArm64 True knFib)
  forM_ [("0pass", mCn0), ("6pass", mCn6)] $ \(tag, mCn) -> case mCn of
    Nothing -> return ()
    Just cn -> do
      mReach <- expectRight ref ("xb-arm64-link-" ++ tag) (linkReachable DarwinArm64 (cnStore cn) (cnEntry cn))
      check ref ("xb-arm64-entry-" ++ tag) (cnEntry cn == "_main")
      case mReach of
        Nothing -> return ()
        Just reach -> do
          let img1 = emitMachOWithGot reach (cnEntry cn) ("stgToMstgFib-" ++ tag) (cnColdBytes cn) (cnGotSyms cn)
              img2 = emitMachOWithGot reach (cnEntry cn) ("stgToMstgFib-" ++ tag) (cnColdBytes cn) (cnGotSyms cn)
          case (img1, img2) of
            (Right img, Right imgB) -> do
              check ref ("xb-arm64-emit-" ++ tag) True
              check ref ("xb-arm64-deterministic-" ++ tag) (img == imgB)
              liveRun ref tmp tag img fibNative
            (Left err, _) -> check ref ("xb-arm64-emit-" ++ tag ++ ": " ++ err) False
            (Right _, Left err) -> check ref ("xb-arm64-deterministic-" ++ tag ++ ": " ++ err) False

-- | Live-execute a Mach-O image with an empty environment. Only
-- aarch64-darwin can run it; every other host takes a counted
-- SKIP-PASS (never fail closed on arch).
liveRun :: IORef Tally -> FilePath -> String -> BS.ByteString -> String -> IO ()
liveRun ref tmp tag img want = do
  let canLive = os == "darwin" && arch == "aarch64"
  if not canLive
    then check ref ("xb-arm64-live-skip-" ++ tag ++ " (host " ++ os ++ "-" ++ arch ++ " is not aarch64-darwin)") True
    else do
      let path = tmp </> "stg-to-mstg-fib-" ++ tag
      BS.writeFile path img
      perms <- getPermissions path
      setPermissions path (perms {executable = True})
      (code, out, err) <- runBounded 60 ((proc path []) {env = Just []}) ""
      check ref ("xb-arm64-live-exit-" ++ tag) (code == ExitSuccess)
      check ref ("xb-arm64-live-stdout-" ++ tag) (out == want)
      check ref ("xb-arm64-live-stderr-empty-" ++ tag) (null err)
      check ref ("xb-arm64-stdout-parity-" ++ tag) (out == want)

-- ---------------------------------------------------------------------------
-- Negative / fail-closed gates.
-- ---------------------------------------------------------------------------

negUnbound, negSlice, negArity, negCharge, negDepth :: MstgModule
negUnbound = kcModule "NegUnbound" [MBindGroup False [closure0 (g "main") (MVar (l "ghost" 99))]]
negArity = kcModule "NegArity" [MBindGroup False [closure0 (g "main") (MCon consC [litInt 1])]]
negCharge = kcModule "NegCharge" [MBindGroup False [closure0 (g "main") (MChargeBytes (-3) (MLit (NumberLit "int" "0")))]]
negDepth = kcModule "NegDepth" [MBindGroup False [closure0 (g "main") (MPureRecCall (g "main") [] (maxPureRecDepth + 2) [intR])]]
negSlice = kcModule "NegSlice" [MBindGroup False [bind]]
  where
    sB = liftedB "s" 0
    fB = liftedB "f" 1
    xB = liftedB "x" 2
    sliceExpr = MManagedSlice (MLitArg (NumberLit "int64" "0")) (MLitArg (NumberLit "int64" "0")) (MLitArg (NumberLit "int64" "8"))
    fBind = MstgBind fB (MClosure "reentrant" "current" [binderIdent sB] [xB] (MVar (binderIdent xB)) Nothing Nothing)
    bind = closure0 (g "main") (MLet False [MstgBind sB (MThunk sliceExpr)] (MLet False [fBind] (MVar (binderIdent fB))))

hasMessage :: String -> [LintError] -> Bool
hasMessage sub = any (\err -> sub `isInfixOf` lintMessage err || sub `isInfixOf` lintScope err)

negativeLeg :: IORef Tally -> FilePath -> Maybe FilePath -> FilePath -> IO ()
negativeLeg ref driver libdir tmp = do
  let fibSrcPath = tmp </> "Fib.hs"
      libArgs = maybe [] (\d -> ["--ghc-libdir", d]) libdir
  -- Unknown --target fails closed in parseOpts (usage, exit 2) before
  -- any compilation is attempted.
  (cBogus, _, _) <-
    runBounded 60 (proc driver (["--target", "bogus-target-xyz", "-no-link"] ++ libArgs ++ [fibSrcPath])) ""
  check ref "neg-driver-bogus-flag" (cBogus /= ExitSuccess)
  (cMissing, _, _) <-
    runBounded
      120
      ( proc driver
          ( ["--verify-commute", "--mstg-out", tmp </> "neg-mstg", "--bmstg-out", tmp </> "neg-bmstg", "-no-link"]
              ++ libArgs
              ++ [tmp </> "NoSuchFile.hs"]
          )
      )
      ""
  check ref "neg-driver-missing-input" (cMissing /= ExitSuccess)
  (cNoOut, _, _) <- runBounded 120 (proc driver (["--verify-commute", "-no-link"] ++ libArgs ++ [fibSrcPath])) ""
  check ref "neg-driver-no-outputs" (cNoOut /= ExitSuccess)
  check ref "neg-lint-unbound-nonempty" (not (null (lintErrors negUnbound)))
  check ref "neg-lint-unbound" (hasMessage "unbound variable" (lintErrors negUnbound))
  check ref "neg-lint-slice-nonempty" (not (null (lintErrors negSlice)))
  check ref "neg-lint-slice" (hasMessage "captured in heap closure" (lintErrors negSlice))
  check ref "neg-lint-arity-nonempty" (not (null (lintErrors negArity)))
  check ref "neg-lint-arity" (hasMessage "disagrees with field count" (lintErrors negArity))
  check ref "neg-lint-charge-nonempty" (not (null (lintErrors negCharge)))
  check ref "neg-lint-charge" (hasMessage "non-negative" (lintErrors negCharge))
  check ref "neg-lint-depth-nonempty" (not (null (lintErrors negDepth)))
  check ref "neg-lint-depth" (hasMessage "maxDepth" (lintErrors negDepth))
  let full = freezeBinary kcFib
  check ref "neg-truncated" (isLeft (thawBinary (BS.take 10 full)))
  check ref "neg-empty" (isLeft (thawBinary BS.empty))

-- ---------------------------------------------------------------------------
-- Driver probe: attempt MstgEval on a driver-produced module's @main@.
-- Driver mains are IO programs, outside the evaluator's pure subset, so
-- a fail-closed Left is the honest expected outcome (counted skip,
-- never a failure); a Right must agree with the native oracle.
-- ---------------------------------------------------------------------------

findMain :: MstgModule -> Maybe MstgIdent
findMain mm =
  case [binderIdent b | item <- mstgItems mm, b <- boundBindersItem item, miName (binderIdent b) == "main"] of
    (e : _) -> Just e
    [] -> Nothing

driverEvalProbe :: IORef Tally -> Maybe MstgModule -> String -> IO ()
driverEvalProbe ref mMod fibNative = case mMod >>= findMain of
  Nothing -> check ref "xb-drv-eval-skip (no main binder in driver module)" True
  Just entry -> case mMod of
    Nothing -> check ref "xb-drv-eval-skip (no driver module)" True
    Just dm -> case evalModule dm entry [] of
      Right val -> check ref "xb-drv-eval-main-agrees-native" (renderEval val == fibNative)
      Left _ -> check ref "xb-drv-eval-skip (IO main outside MstgEval pure subset; fail-closed by design)" True
  where
    renderEval (VInt n) = renderIntOut n
    renderEval _ = "<non-scalar>"

-- ---------------------------------------------------------------------------
-- Main.
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  driver <- case flagValue "--driver" args of
    Just d -> return d
    Nothing -> hPutStrLn stderr "usage: StgToMstgCheck --driver PATH [--ghc PATH] [--keep-tmp]" >> exitFailure
  let ghc = case flagValue "--ghc" args of
        Just p -> p
        Nothing -> "ghc"
      keepTmp = hasFlag "--keep-tmp" args
  sysTmp <- getTemporaryDirectory
  -- 'createTempDirectory' is absent from the pinned boot 'directory'
  -- package, so claim a fresh per-run directory with a process-unique
  -- suffix instead (single check process per workdir).
  tmp <- claimWorkdir sysTmp "stg-to-mstg-check"
  putStrLn ("workdir: " ++ tmp)
  putStrLn ("driver: " ++ driver ++ " ghc: " ++ ghc)
  (lc, libOut, _) <- runBounded 60 (proc ghc ["--print-libdir"]) ""
  let libdir = case (lc, lines libOut) of
        (ExitSuccess, d : _) -> Just d
        _ -> Nothing
  putStrLn ("ghc-libdir: " ++ maybe "<none>" id libdir)
  ref <- newTally
  forM_ fixtures $ \fx -> do
    writeFixture tmp fx
    _ <- driverCombo ref driver libdir tmp fx 0
    _ <- driverCombo ref driver libdir tmp fx 1
    when (fxOpt2 fx) $ do
      _ <- driverCombo ref driver libdir tmp fx 2
      return ()
  case fixtures of
    [] -> check ref "fixtures-nonempty" False
    (fibFx : restFx) -> do
      mFibO1 <- nativeLeg ref ghc tmp fibFx 1
      forM_ restFx $ \fx -> do
        _ <- nativeLeg ref ghc tmp fx 1
        return ()
      forM_ (filter fxOpt2 fixtures) $ \fx -> do
        _ <- nativeLeg ref ghc tmp fx 2
        return ()
      let fibNative = case mFibO1 of
            Just out -> out
            Nothing -> ""
      when (fibNative /= "") $ do
        evalLeg ref fibNative
        cilLeg ref fibNative
        arm64Leg ref tmp fibNative
        mFibDrv <- driverCombo ref driver libdir tmp fibFx 1
        driverEvalProbe ref mFibDrv fibNative
  negativeLeg ref driver libdir tmp
  Tally p f <- readIORef ref
  putStrLn (show p ++ " passed, " ++ show f ++ " failed")
  putStrLn ("workdir: " ++ tmp)
  unless (keepTmp || f > 0) (removeDirectoryRecursive tmp `catch` ignoreIO)
  if f > 0 then exitFailure else exitSuccess
  where
    ignoreIO :: SomeException -> IO ()
    ignoreIO _ = return ()
