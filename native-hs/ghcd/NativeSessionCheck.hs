-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Triad check for 'GHC.Driver.NativeSession.nativeSession' (Goal 0037
-- stage1-to-stage2 self-host door).  Standalone (no Cabal):
--
-- > ghc -O0 -Wall -Werror -package ghc -o NativeSessionCheck NativeSessionCheck.hs
-- > GHC_JVM_GHC_LIBDIR=<pinned libdir> ./NativeSessionCheck libdir fresh-directory
--
-- (+) real -c / -dynamic-too / -M / object-link / --make-link native
--     compiles produce .o\/.dyn_o\/.hi, a Makefile fragment naming the
--     home dependency, and a runnable executable printing 42.
-- (-) empty argv, a bogus flag, a missing file and a type error all
--     throw IOError; the type error leaves no .o behind.
-- (regression) the exact P1.hs reproducer (@entry = 2147483647@)
--     compiles -c on this door, where pre-fix there was no in-process
--     native session at all (and the unified binary could not emit
--     native objects).
module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (unless)
import Data.List (isInfixOf)
import System.Directory (createDirectoryIfMissing, doesPathExist, doesFileExist)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcess)

import GHC.Driver.NativeSession (nativeSession)

must :: String -> Bool -> IO ()
must label ok = unless ok $ do
  hPutStrLn stderr ("FAIL: " ++ label)
  exitFailure

mustThrow :: String -> IO () -> IO ()
mustThrow label act = do
  r <- try act :: IO (Either SomeException ())
  case r of
    Left _ -> pure ()
    Right () -> do
      hPutStrLn stderr ("FAIL (expected throw): " ++ label)
      exitFailure

write :: FilePath -> String -> IO ()
write p = writeFile p

main :: IO ()
main = do
  args <- getArgs
  envLib <- lookupEnv "GHC_JVM_GHC_LIBDIR"
  let libdir = case args of
        (l : _) -> l
        [] -> maybe "" id envLib
  must "libdir supplied" (not (null libdir))
  root <- case args of
    [_, fresh] -> pure fresh
    _ -> ioError (userError "provide a libdir and a fresh directory")
  must "fresh scratch directory" . not =<< doesPathExist root
  let src = root </> "src"
      od = root </> "od"
      prog = root </> "prog"
      prog2 = root </> "prog2"
  mapM_ (createDirectoryIfMissing True) [src, od]
  write (src </> "Lib.hs") "module Lib where\nanswer :: Int -> Int\nanswer x = x + 1\n"
  write (src </> "Main.hs") "module Main where\nimport Lib (answer)\nmain :: IO ()\nmain = print (answer 41)\n"
  -- Regression fixture: exact pre-fix P1.hs reproducer.
  write (src </> "P1.hs") "module P1 where\nentry :: Int\nentry = 2147483647\n"
  write (src </> "Bad.hs") "module Bad where\nbad :: Int\nbad = \"nope\"\n"

  -- Regression: exact P1.hs compiles -c in-process.
  nativeSession libdir ["-c", src </> "P1.hs", "-odir", od, "-hidir", od]
  must "P1.o" =<< doesFileExist (od </> "P1.o")
  must "P1.hi" =<< doesFileExist (od </> "P1.hi")
  putStrLn "PASS regression P1 -c"

  -- (+): --make -c -dynamic-too over a home dependency.
  nativeSession libdir ["--make", "-c", src </> "Lib.hs", src </> "Main.hs", "-odir", od, "-hidir", od, "-dynamic-too"]
  must "Lib.o" =<< doesFileExist (od </> "Lib.o")
  must "Lib.dyn_o" =<< doesFileExist (od </> "Lib.dyn_o")
  must "Main.hi" =<< doesFileExist (od </> "Main.hi")
  putStrLn "PASS + compile -c -dynamic-too"

  -- (+): -M dependency generation to -MF file.
  let dep = root </> "deps.mk"
  nativeSession libdir ["-M", src </> "Main.hs", "-i" ++ src, "-MF", dep]
  depText <- readFile dep
  must "dep names Main.o" ("Main.o" `isInfixOf` depText)
  must "dep names Lib.hs" ("Lib.hs" `isInfixOf` depText)
  putStrLn "PASS + -M"

  -- (+): link previously built objects only (Cabal object-link shape).
  nativeSession libdir [od </> "Main.o", od </> "Lib.o", "-o", prog]
  out <- readProcess prog [] ""
  must "object-linked prog prints 42" (out == "42\n")
  putStrLn "PASS + link objects"

  -- (+): --make source link straight to executable.
  nativeSession libdir ["--make", src </> "Main.hs", "-i" ++ src, "-odir", od, "-hidir", od, "-o", prog2]
  out2 <- readProcess prog2 [] ""
  must "--make-linked prog2 prints 42" (out2 == "42\n")
  putStrLn "PASS + --make link"

  -- (-): refusals throw and leave no artifact.
  mustThrow "empty argv" (nativeSession libdir [])
  mustThrow "empty libdir" (nativeSession "" ["-c", src </> "Lib.hs"])
  mustThrow "bogus flag" (nativeSession libdir ["--definitely-not-a-ghc-flag-299", src </> "Lib.hs"])
  mustThrow "missing file" (nativeSession libdir ["-c", src </> "NoSuch.hs", "-odir", od])
  mustThrow "type error" (nativeSession libdir ["-c", src </> "Bad.hs", "-odir", od, "-hidir", od])
  badObj <- doesFileExist (od </> "Bad.o")
  must "no Bad.o after type error" (not badObj)
  putStrLn "PASS - refusals"
  putStrLn "ALL PASS"
