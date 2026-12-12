-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE LambdaCase #-}
-- | Acceptance for 'captureDriverSources' (Goal 0037 in-process capture):
--
-- * @+@ real pinned-GHC capture of ordinary sources (LANGUAGE pragmas,
--   multi-module imports) by actual path at @-O0@ and @-O1@, module
--   names taken from the dependency graph, user files byte-unchanged,
--   no @.o@\/.hi@\/.hie@ leaked into the source tree, no scratch leaked.
-- * @-@ type errors, missing files, missing imports, bad libdirs, bad
--   opt flags and empty requests all fail closed as 'Left'.
-- * Regression (exact pre-fix failure): a nested module @Foo.Bar@ in
--   @src\/Foo\/Bar.hs@. The old @compileInTreeModules@ scoped modules by
--   @takeBaseName@ (@\"Bar\"@), so capture reported it missing forever.
--
-- Run: @check --ghc-libdir DIR [--keep-tmp]@ (exit 0 iff all pass).
module Main (main) where
import Control.Exception (SomeException, try)
import Control.Monad (unless, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (isInfixOf, isPrefixOf, sort)
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , doesFileExist
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  )
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>), takeDirectory)
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, stderr, stdout)
import MstgAst (MstgModule (..))
import GHC.Driver.MstgCapture (captureDriverSources)
data Tally = Tally !Int !Int

check :: IORef Tally -> String -> Bool -> IO ()
check ref name ok = do
  atomicModifyIORef' ref (\case Tally t f -> (Tally (t + 1) (if ok then f else f + 1), ()))
  unless ok (putStrLn ("FAIL " ++ name))

libHs :: String
libHs = "{-# LANGUAGE BangPatterns #-}\nmodule Lib where\n\nanswer :: Int -> Int\nanswer x = x + 1\n"

barHs :: String
barHs = "{-# LANGUAGE BangPatterns #-}\nmodule Foo.Bar where\n\n{-# NOINLINE entry #-}\nentry :: Int\nentry = 40 + 2\n"

mainHs :: String
mainHs = "module App where\n\nimport qualified Lib\nimport qualified Foo.Bar as Bar\n\nentry :: Int\nentry = Lib.answer Bar.entry - 1\n"

writeSrc :: FilePath -> String -> IO ()
writeSrc path content = do
  createDirectoryIfMissing True (takeDirectory path)
  writeFile path content

claimDir :: FilePath -> String -> IO FilePath
claimDir parent tag = go (0 :: Int)
  where
    go n = do
      r <- try (createDirectory (parent </> tag ++ "-" ++ show n))
        :: IO (Either SomeException ())
      case r of
        Right () -> pure (parent </> tag ++ "-" ++ show n)
        Left _ -> go (n + 1)

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

namesOf :: Either String [MstgModule] -> [String]
namesOf (Right mods) = sort (map mstgName mods)
namesOf (Left _) = []

describe :: Either String [MstgModule] -> String
describe (Right mods) = show (sort (map mstgName mods))
describe (Left err) = "Left " ++ take 300 err

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  libdir <- case lookupFlag "--ghc-libdir" args of
    Just d -> pure d
    Nothing -> do
      hPutStrLn stderr "usage: check --ghc-libdir DIR [--keep-tmp]"
      exitFailure
  ref <- newIORef (Tally 0 0)
  sysTmp <- getTemporaryDirectory
  scratchBefore <- listDirectory sysTmp
  work <- claimDir sysTmp "capture-src-check"
  let src = work </> "src"
      targetMain = src </> "App.hs"
      targetLib = src </> "Lib.hs"
      targetBar = src </> "Foo" </> "Bar.hs"
  writeSrc targetLib libHs
  writeSrc targetBar barHs
  writeSrc targetMain mainHs
  -- Positive: all targets at -O0, then Main alone at -O1 (imports pulled
  -- by dependency analysis through the include dir).
  r0 <- captureDriverSources libdir "-O0" [] [src] [targetMain, targetLib, targetBar]
  check ref ("pos:O0-names " ++ describe r0) (namesOf r0 == ["App", "Foo.Bar", "Lib"])
  r1 <- captureDriverSources libdir "-O1" [] [src] [targetMain]
  check ref ("pos:O1-names " ++ describe r1) (namesOf r1 == ["App", "Foo.Bar", "Lib"])
  -- No rewrites, no leaked outputs in the user tree.
  backLib <- readFile targetLib
  backBar <- readFile targetBar
  backMain <- readFile targetMain
  check ref "pos:unchanged" (backLib == libHs && backBar == barHs && backMain == mainHs)
  leaked <- mapM (doesFileExist . (src </>))
    ["App.o", "App.hi", "App.hie", "Lib.hie", "Foo/Bar.o", "Foo/Bar.hie"]
  check ref "pos:no-leaks" (not (or leaked))
  srcEntries <- listDirectory src
  barEntries <- listDirectory (src </> "Foo")
  check ref "pos:tree" (sort srcEntries == ["App.hs", "Foo", "Lib.hs"] && barEntries == ["Bar.hs"])
  -- Negative: fail closed, never a crash or partial capture.
  rBad <- captureDriverSources libdir "-O99" [] [src] [targetMain]
  check ref "neg:opt" (isLeft rBad)
  rMissing <- captureDriverSources libdir "-O1" [] [src] [src </> "Nope.hs"]
  check ref "neg:missing-file" (isLeft rMissing)
  rEmpty <- captureDriverSources libdir "-O1" [] [src] []
  check ref "neg:empty" (isLeft rEmpty)
  rLibdir <- captureDriverSources "/nonexistent-libdir-0037" "-O1" [] [src] [targetMain]
  check ref "neg:libdir" (isLeft rLibdir)
  let badDir = work </> "bad"
  writeSrc (badDir </> "Bad.hs") "module Bad where\n\nentry :: Int\nentry = \"no\"\n"
  rType <- captureDriverSources libdir "-O1" [] [badDir] [badDir </> "Bad.hs"]
  check ref "neg:type-error" (isLeft rType)
  case rType of
    Left err -> check ref "neg:type-error-diag" ("Bad" `isInfixOf` err)
    Right _ -> check ref "neg:type-error-diag" False
  writeSrc (badDir </> "Orphan.hs") "module Orphan where\n\nimport NoSuchModule37\n\nentry :: Int\nentry = 1\n"
  rImport <- captureDriverSources libdir "-O1" [] [badDir] [badDir </> "Orphan.hs"]
  check ref "neg:missing-import" (isLeft rImport)
  -- Scratch hygiene: no ghc-capture-* directory survives the calls.
  scratchAfter <- listDirectory sysTmp
  let leakedScratch =
        [d | d <- scratchAfter, "ghc-capture-" `isPrefixOf` d, d `notElem` scratchBefore]
  check ref "neg:no-scratch-leak" (null leakedScratch)
  when ("--keep-tmp" `notElem` args) (removeDirectoryRecursive work)
  Tally total fails <- atomicModifyIORef' ref (\t@(Tally _ _) -> (t, t))
  putStrLn ("capture-check: " ++ show (total - fails) ++ "/" ++ show total ++ " pass")
  unless (fails == 0) exitFailure
  where
    lookupFlag _ [] = Nothing
    lookupFlag k (a : b : rest)
      | a == k = Just b
      | otherwise = lookupFlag k (b : rest)
    lookupFlag _ _ = Nothing
