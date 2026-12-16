-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Triad check for 'GHC.Driver.NativeSession.nativeSession' (Goal 0037
-- stage1-to-stage2 self-host door).  Standalone (no Cabal):
--
-- > ghc -O0 -Wall -Werror -package ghc -i. -inative-hs/ghcd -inative-hs/mstg -o NativeSessionCheck NativeSessionCheck.hs
-- > GHC_JVM_GHC_LIBDIR=<pinned libdir> ./NativeSessionCheck libdir fresh-directory
--
-- (+) real -c / -dynamic-too / -M / object-link / --make-link native
--     compiles produce .o\/.dyn_o\/.hi, a Makefile fragment naming the
--     home dependency, and a runnable executable printing 42.
-- (-) empty argv, a bogus flag, a missing file and a type error all
--     throw IOError; the type error leaves no .o behind.
-- (backpack) elaborated @--backpack -fno-code@ writes genuine @.hi@
--     intra-recipe with no @.o@; @-fno-write-interface@ (raw, last in
--     either order, or via @\@args\@) refuses with no @.hi@/@.o@, and
--     @-fwrite-interface@ last wins with genuine @.hi@ and no @.o@.
-- (regression) the exact P1.hs reproducer (@entry = 2147483647@)
--     compiles -c on this door, where pre-fix there was no in-process
--     native session at all (and the unified binary could not emit
--     native objects).
module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (unless)
import Data.List (isInfixOf, isSuffixOf)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist,
                         doesPathExist, doesFileExist, listDirectory,
                         withCurrentDirectory)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcess)

import GHC.Driver.NativeSession (nativeSession, nativeBackpackCompile, nativeBackpackTypecheck)
import GHC.Driver.BackpackCapture (finishBackpackCapture, formatBackpackCaptureFailures, newBackpackCapture, recordBackpackUnitKinds)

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

listFilesRecursive :: FilePath -> IO [FilePath]
listFilesRecursive dir = do
  entries <- listDirectory dir
  concat <$> mapM step entries
  where
    step e = do
      let p = dir </> e
      isDir <- doesDirectoryExist p
      if isDir then listFilesRecursive p else pure [p]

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

  -- The pinned static oracle supports Backpack independently of
  -- whether dynamic interfaces were installed for the native checks.
  checkSignatureOnly libdir root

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

  -- Backpack .hi triad (bkp01 shape). Regression: elaborated shape
  -- (-fno-code only, no -fwrite-interface) must write genuine .hi
  -- into the ephemeral outputdir for intra-recipe instantiation,
  -- with no object code. (+): explicit -fwrite-interface likewise.
  -- (-): explicit -fno-write-interface fails closed, no .hi.
  -- See Note [Backpack typecheck-only interface writing].
  let bkpText = unlines
        [ "unit p where"
        , "    signature H where"
        , "        data T"
        , "        x :: Bool"
        , "    module A where"
        , "        import H"
        , "        data A = MkA T"
        , "        y = x"
        , ""
        , "unit q where"
        , "    dependency p[H=<H>]"
        , ""
        , "unit h where"
        , "    module H where"
        , "        data T = T"
        , "        x = True"
        , ""
        , "unit r where"
        , "    dependency h"
        , "    dependency q[H=h:H]"
        ]
  mapM_ (\d -> createDirectoryIfMissing True (root </> d))
        ["bkpReg", "bkpPos", "bkpNeg", "bkpOrdOn", "bkpOrdOff", "bkpAtOff"]
  write (root </> "bkpReg/mini.bkp") bkpText
  withCurrentDirectory (root </> "bkpReg") $
    nativeBackpackTypecheck libdir
      ["--backpack", "mini.bkp", "-fno-code", "-outputdir", "mini.out"]
  must "bkpReg H.hi" =<< doesFileExist (root </> "bkpReg/mini.out/p/H.hi")
  must "bkpReg A.hi" =<< doesFileExist (root </> "bkpReg/mini.out/p/A.hi")
  objs <- listFilesRecursive (root </> "bkpReg/mini.out")
  must "bkpReg no .o" (not (any (".o" `isSuffixOf`) objs))
  putStrLn "PASS regression backpack elaborated .hi"
  write (root </> "bkpPos/mini.bkp") bkpText
  withCurrentDirectory (root </> "bkpPos") $
    nativeBackpackTypecheck libdir
      ["--backpack", "mini.bkp", "-fno-code", "-fwrite-interface",
       "-outputdir", "mini.out"]
  must "bkpPos H.hi" =<< doesFileExist (root </> "bkpPos/mini.out/p/H.hi")
  putStrLn "PASS + backpack -fwrite-interface .hi"
  write (root </> "bkpNeg/mini.bkp") bkpText
  mustThrow "backpack -fno-write-interface" $
    withCurrentDirectory (root </> "bkpNeg") $
      nativeBackpackTypecheck libdir
        ["--backpack", "mini.bkp", "-fno-code", "-fno-write-interface",
         "-outputdir", "mini.out"]
  must "bkpNeg no H.hi" . not
    =<< doesFileExist (root </> "bkpNeg/mini.out/p/H.hi")
  putStrLn "PASS - backpack -fno-write-interface"
  -- Both flag orders: the pinned parser's last spelling wins over the
  -- seeded default. (-fno- last refuses; -fwrite- last writes .hi.)
  write (root </> "bkpOrdOff/mini.bkp") bkpText
  mustThrow "backpack -fwrite-interface -fno-write-interface" $
    withCurrentDirectory (root </> "bkpOrdOff") $
      nativeBackpackTypecheck libdir
        ["--backpack", "mini.bkp", "-fno-code", "-fwrite-interface",
         "-fno-write-interface", "-outputdir", "mini.out"]
  must "bkpOrdOff no H.hi" . not
    =<< doesFileExist (root </> "bkpOrdOff/mini.out/p/H.hi")
  ordOffOut <- doesDirectoryExist (root </> "bkpOrdOff/mini.out")
  ordOffObjs <- if ordOffOut
                  then listFilesRecursive (root </> "bkpOrdOff/mini.out")
                  else pure []
  must "bkpOrdOff no .o" (not (any (".o" `isSuffixOf`) ordOffObjs))
  putStrLn "PASS - backpack -fwrite-interface -fno-write-interface"
  write (root </> "bkpOrdOn/mini.bkp") bkpText
  withCurrentDirectory (root </> "bkpOrdOn") $
    nativeBackpackTypecheck libdir
      ["--backpack", "mini.bkp", "-fno-code", "-fno-write-interface",
       "-fwrite-interface", "-outputdir", "mini.out"]
  must "bkpOrdOn H.hi" =<< doesFileExist (root </> "bkpOrdOn/mini.out/p/H.hi")
  ordOnObjs <- listFilesRecursive (root </> "bkpOrdOn/mini.out")
  must "bkpOrdOn no .o" (not (any (".o" `isSuffixOf`) ordOnObjs))
  putStrLn "PASS + backpack -fno-write-interface -fwrite-interface"
  -- (-) @args opt-out: response-file expansion happens inside the
  -- pinned parser, so the seeded default must not override it.
  -- Regression for the raw-rest bypass: pre-fix this wrote .hi.
  write (root </> "bkpAtOff/mini.bkp") bkpText
  write (root </> "bkpAtOff/args.rsp") "-fno-write-interface\n"
  mustThrow "backpack @args -fno-write-interface" $
    withCurrentDirectory (root </> "bkpAtOff") $
      nativeBackpackTypecheck libdir
        ["--backpack", "mini.bkp", "-fno-code", "@args.rsp",
         "-outputdir", "mini.out"]
  must "bkpAtOff no H.hi" . not
    =<< doesFileExist (root </> "bkpAtOff/mini.out/p/H.hi")
  atOut <- doesDirectoryExist (root </> "bkpAtOff/mini.out")
  atObjs <- if atOut
              then listFilesRecursive (root </> "bkpAtOff/mini.out")
              else pure []
  must "bkpAtOff no .o" (not (any (".o" `isSuffixOf`) atObjs))
  putStrLn "PASS - backpack @args -fno-write-interface"

  -- Backpack concrete triad (bkp01 shape): the concrete door
  -- compiles real units through pinned doBackpack and returns
  -- captured STG; indefinite units still typecheck to .hi only.
  -- Regression: pre-fix this shape was forced through -fno-code and
  -- captured nothing, and a shaped -o died on the dynamic-output
  -- gate. (+): captured H/A, no .o anywhere, shaped -o accepted.
  -- (-): -fno-code, -fno-write-interface, and a type error in a
  -- concrete unit all fail closed on the concrete door.
  let bkpBadText = unlines
        [ "unit h where"
        , "    module H where"
        , "        data T = T"
        , "        x :: Int"
        , "        x = True"
        , ""
        ]
  mapM_ (\d -> createDirectoryIfMissing True (root </> d))
        ["bkpCompile", "bkpCompileNeg", "bkpCompileBad", "bkpCompileRun", "bkpCompileAtOff", "bkpCompileInnerTH", "bkpIndef", "bkpCompileDyn", "bkpPragmaPos", "bkpPragmaConc", "bkpPragmaPgm", "bkpPragmaPkgDb", "bkpPragmaWorkDir", "bkpPragmaTH"]
  -- (+) capture-failure report names every failed module, sorted
  -- by (unit, module) -- regression: pre-fix only the last-recorded
  -- failure (the prepend head) was ever reported. The hook itself
  -- now throws this report, aborting pinned elaboration (see
  -- Note [Backpack capture failure aborts elaboration]).
  must "capture failure text names every module sorted"
    (formatBackpackCaptureFailures [(("zunit", "B"), ["e2"]), (("aunit", "A"), ["e1"])]
     == "backpack capture: module failures: aunit/A: e1; zunit/B: e2")
  putStrLn "PASS + backpack capture failures all reported sorted"
  write (root </> "bkpCompile/mini.bkp") bkpText
  withCurrentDirectory (root </> "bkpCompile") $ do
    r <- nativeBackpackCompile libdir
           ["--backpack", "mini.bkp", "-outputdir", "mini.out"]
    case r of
      Left why -> do hPutStrLn stderr ("FAIL bkpCompile: " ++ why); exitFailure
      Right captured -> do
        must "bkpCompile captured non-empty" (not (null captured))
        must "bkpCompile captured H" (any (\((_, m), _) -> m == "H") captured)
        must "bkpCompile captured A" (any (\((_, m), _) -> m == "A") captured)
  compileObjs <- listFilesRecursive (root </> "bkpCompile/mini.out")
  must "bkpCompile no .o" (not (any (".o" `isSuffixOf`) compileObjs))
  putStrLn "PASS + backpack concrete capture (bkpCompile captured)"
  write (root </> "bkpCompileNeg/mini.bkp") bkpText
  mustThrow "backpack compile refuses -fno-code" $
    withCurrentDirectory (root </> "bkpCompileNeg") $ do
      _ <- nativeBackpackCompile libdir
             ["--backpack", "mini.bkp", "-fno-code", "-outputdir", "mini.out"]
      pure ()
  putStrLn "PASS - backpack compile refuses -fno-code"
  write (root </> "bkpCompileBad/mini.bkp") bkpBadText
  mustThrow "backpack compile type error" $
    withCurrentDirectory (root </> "bkpCompileBad") $ do
      _ <- nativeBackpackCompile libdir
             ["--backpack", "mini.bkp", "-outputdir", "mini.out"]
      pure ()
  putStrLn "PASS - backpack compile type error fails closed"
  -- Regression: a shaped bare -o must reach capture; pre-fix the
  -- session refused any dynOutputFile before doBackpack ran.
  write (root </> "bkpCompileRun/mini.bkp") bkpText
  withCurrentDirectory (root </> "bkpCompileRun") $ do
    r <- nativeBackpackCompile libdir
           ["--backpack", "mini.bkp", "-o", "mini", "-outputdir", "mini.out"]
    case r of
      Left why -> do hPutStrLn stderr ("FAIL bkpCompileRun: " ++ why); exitFailure
      Right captured ->
        must "bkpCompileRun captured H" (any (\((_, m), _) -> m == "H") captured)
  runObjs <- listFilesRecursive (root </> "bkpCompileRun/mini.out")
  must "bkpCompileRun no .o" (not (any (".o" `isSuffixOf`) runObjs))
  -- The session must not write the user's -o name itself (nested
  -- elaboration has outputFile_ cleared); GhcdMain publishes there.
  must "bkpCompileRun no output file" . not
    =<< doesFileExist (root </> "bkpCompileRun/mini")
  putStrLn "PASS regression backpack compile shaped -o captured"
  write (root </> "bkpCompileAtOff/mini.bkp") bkpText
  mustThrow "backpack compile refuses -fno-write-interface" $
    withCurrentDirectory (root </> "bkpCompileAtOff") $ do
      _ <- nativeBackpackCompile libdir
             ["--backpack", "mini.bkp", "-fno-write-interface", "-outputdir", "mini.out"]
      pure ()
  putStrLn "PASS - backpack compile refuses -fno-write-interface"
  -- (-) F2 validation leg (concrete lane): an inner LANGUAGE
  -- TemplateHaskell pragma plus a term splice inside an inline
  -- module must refuse fail-closed. Validated against pinned
  -- hsModuleToModSummary (ms_hspp_opts = dflags, pre-parsed
  -- inline module, no external .hs re-read): the inner pragma
  -- cannot enable TH on this lane, so elaboration refuses before
  -- any splice runs. See Note [Backpack inner pragmas and inline
  -- modules] in GHC.Driver.BackpackCapture.
  let bkpInnerTHText = unlines
        [ "unit p where"
        , "    module Prov where"
        , "        v :: Int"
        , "        v = 1"
        , ""
        , "unit main where"
        , "    dependency p"
        , "    module Main where"
        , "        import Prov (v)"
        , "        import Language.Haskell.TH (litE, integerL)"
        , "        {-# LANGUAGE TemplateHaskell #-}"
        , "        x :: Int"
        , "        x = $(litE (integerL 41))"
        , "        main :: IO ()"
        , "        main = print (x + v)"
        , ""
        ]
  write (root </> "bkpCompileInnerTH/mini.bkp") bkpInnerTHText
  mustThrow "backpack compile inner TemplateHaskell pragma refuses" $
    withCurrentDirectory (root </> "bkpCompileInnerTH") $ do
      _ <- nativeBackpackCompile libdir
             ["--backpack", "mini.bkp", "-outputdir", "mini.out"]
      pure ()
  putStrLn "PASS - backpack compile inner TemplateHaskell pragma refuses"
  -- (+)/(regression) genuinely indefinite-only recipes (bkp07
  -- shape): pinned doBackpack elaborates through TcSessions,
  -- writes interfaces, produces no STG upstream either. The
  -- concrete door must accept the empty capture on pinned
  -- addUnit evidence (every registered unit indefinite), write
  -- genuine .hi, and produce no .o and no executable.
  let bkpIndefText = unlines
        [ "unit p where"
        , "    signature A where"
        , "        foo :: a -> a"
        , ""
        , "unit q where"
        , "    dependency p[A=<A>]"
        , "    module B where"
        , "        import A"
        , "        bar x = foo (x + x)"
        , ""
        ]
  write (root </> "bkpIndef/mini.bkp") bkpIndefText
  withCurrentDirectory (root </> "bkpIndef") $ do
    r <- nativeBackpackCompile libdir
           ["--backpack", "mini.bkp", "-outputdir", "mini.out"]
    case r of
      Left why -> do hPutStrLn stderr ("FAIL bkpIndef: " ++ why); exitFailure
      Right captured ->
        must "bkpIndef indefinite-only empty capture" (null captured)
  must "bkpIndef B.hi" =<< doesFileExist (root </> "bkpIndef/mini.out/q/B.hi")
  must "bkpIndef A.hi" =<< doesFileExist (root </> "bkpIndef/mini.out/p/A.hi")
  indefObjs <- listFilesRecursive (root </> "bkpIndef/mini.out")
  must "bkpIndef no .o" (not (any (".o" `isSuffixOf`) indefObjs))
  putStrLn "PASS + backpack indefinite-only typechecks (bkpIndef)"
  -- (-): -dyno sets dynOutputFile_, never the shaped -o: refused
  -- by the parsed gate before elaboration, whatever the raw scan.
  write (root </> "bkpCompileDyn/mini.bkp") bkpText
  mustThrow "backpack compile refuses -dyno" $
    withCurrentDirectory (root </> "bkpCompileDyn") $ do
      _ <- nativeBackpackCompile libdir
             ["--backpack", "mini.bkp", "-dyno", "mini-dyn", "-outputdir", "mini.out"]
      pure ()
  must "bkpCompileDyn no dyn output" . not
    =<< doesFileExist (root </> "bkpCompileDyn/mini-dyn")
  putStrLn "PASS - backpack compile refuses -dyno (bkpCompileDyn)"
  -- Standard recipe pragmas (w300 backpack cluster): ordinary
  -- upstream LANGUAGE names (RecordWildCards, NamedFieldPuns) and
  -- OPTIONS_GHC warning flags (-Wall) in the .bkp header ride the
  -- pinned parser on both doors; pre-fix the exact-token allowlist
  -- refused the whole recipe with "flag-bearing pragmas". (-):
  -- tool-override / path-escape header flags (-pgmL, -package-db,
  -- -working-dir) and execution-adjacent -XTemplateHaskell still
  -- refuse the whole list before elaboration. See Note [Backpack
  -- standard recipe pragmas] in GHC.Driver.NativeSession.
  let bkpPragmaText = unlines
        [ "{-# LANGUAGE RecordWildCards, NamedFieldPuns #-}"
        , "{-# OPTIONS_GHC -Wall #-}"
        , "unit p where"
        , "    module M where"
        , "        data R = R { a :: Int }"
        , "        f :: R -> Int"
        , "        f R{..} = a"
        , ""
        ]
  write (root </> "bkpPragmaPos/mini.bkp") bkpPragmaText
  withCurrentDirectory (root </> "bkpPragmaPos") $
    nativeBackpackTypecheck libdir
      ["--backpack", "mini.bkp", "-fno-code", "-fwrite-interface",
       "-outputdir", "mini.out"]
  must "bkpPragmaPos M.hi" =<< doesFileExist (root </> "bkpPragmaPos/mini.out/p/M.hi")
  putStrLn "PASS + backpack standard header pragmas typecheck (bkpPragmaPos)"
  write (root </> "bkpPragmaConc/mini.bkp") bkpPragmaText
  withCurrentDirectory (root </> "bkpPragmaConc") $ do
    r <- nativeBackpackCompile libdir
           ["--backpack", "mini.bkp", "-outputdir", "mini.out"]
    case r of
      Left why -> do hPutStrLn stderr ("FAIL bkpPragmaConc: " ++ why); exitFailure
      Right captured ->
        must "bkpPragmaConc captured M" (any (\((_, m), _) -> m == "M") captured)
  putStrLn "PASS + backpack standard header pragmas compile (bkpPragmaConc)"
  let refusePragma dir hdr = do
        write (root </> (dir ++ "/mini.bkp")) (hdr ++ "\n" ++ bkpPragmaText)
        mustThrow ("backpack header pragma refuses: " ++ hdr) $
          withCurrentDirectory (root </> dir) $
            nativeBackpackTypecheck libdir
              ["--backpack", "mini.bkp", "-fno-code",
               "-fwrite-interface", "-outputdir", "mini.out"]
  refusePragma "bkpPragmaPgm" "{-# OPTIONS_GHC -pgmL evil.sh #-}"
  refusePragma "bkpPragmaPkgDb" "{-# OPTIONS_GHC -package-db /tmp/evil-pkgdb #-}"
  refusePragma "bkpPragmaWorkDir" "{-# OPTIONS_GHC -working-dir /tmp #-}"
  refusePragma "bkpPragmaTH" "{-# LANGUAGE TemplateHaskell #-}"
  putStrLn "PASS - backpack unsafe header pragmas refuse (bkpPragmaPgm/PkgDb/WorkDir/TH)"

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


checkSignatureOnly :: FilePath -> FilePath -> IO ()
checkSignatureOnly libdir root = do
  createDirectoryIfMissing True (root </> "bkpSigOnly")
  -- Regression (bkp16 shape): definite signature-only units
  -- elaborate no concrete module, so pinned buildUnit registers
  -- them with unitExposedModules == []. Pre-fix the concrete door
  -- refused this shape as an omitted compilation. The door must
  -- now accept the empty capture on that checked evidence, write
  -- genuine .hi, and produce no .o. Accepted-empty is typecheck
  -- evidence only: it credits no compiled artifact.
  let bkpSigOnlyText = unlines
        [ "{-# LANGUAGE MagicHash #-}"
        , "unit p where"
        , "    dependency base"
        , "    signature Int where"
        , "        import GHC.Exts"
        , "        data Int = I# Int#"
        , "unit q where"
        , "    dependency p[Int=base:GHC.Exts]"
        ]
  write (root </> "bkpSigOnly/mini.bkp") bkpSigOnlyText
  withCurrentDirectory (root </> "bkpSigOnly") $ do
    r <- nativeBackpackCompile libdir
           ["--backpack", "mini.bkp", "-outputdir", "mini.out"]
    case r of
      Left why -> do hPutStrLn stderr ("FAIL bkpSigOnly: " ++ why); exitFailure
      Right captured ->
        must "bkpSigOnly signature-only empty capture" (null captured)
  must "bkpSigOnly Int.hi" =<< doesFileExist (root </> "bkpSigOnly/mini.out/p/Int.hi")
  sigObjs <- listFilesRecursive (root </> "bkpSigOnly/mini.out")
  must "bkpSigOnly no .o" (not (any (".o" `isSuffixOf`) sigObjs))
  putStrLn "PASS regression backpack definite signature-only typechecks (bkpSigOnly)"
  -- (-)/(+) unit-evidence triad: evidence is
  -- (unitIsIndefinite, null unitExposedModules). An empty capture
  -- with any definite unit exposing a concrete module means a
  -- concrete compilation was omitted: fail closed (identical
  -- error). Likewise a run registering no units never succeeds
  -- empty. Indefinite units (exposing signature modules or not)
  -- and definite signature-only units succeed empty.
  storeOmit <- newBackpackCapture
  recordBackpackUnitKinds storeOmit [(True, True), (False, False)]
  omitResult <- finishBackpackCapture storeOmit
  must "bkpCompileOmit definite exposed unit fails closed"
    (either (== "backpack capture: no STG module captured (fail closed)") (const False) omitResult)
  storeOmitOnly <- newBackpackCapture
  recordBackpackUnitKinds storeOmitOnly [(False, False)]
  omitOnlyResult <- finishBackpackCapture storeOmitOnly
  must "bkpCompileOmit sole definite exposed unit fails closed"
    (either (== "backpack capture: no STG module captured (fail closed)") (const False) omitOnlyResult)
  storeNone <- newBackpackCapture
  noneResult <- finishBackpackCapture storeNone
  must "bkpCompileOmit no units fails closed"
    (either (== "backpack capture: no STG module captured (fail closed)") (const False) noneResult)
  storeIndef <- newBackpackCapture
  recordBackpackUnitKinds storeIndef [(True, False), (True, True)]
  indefResult <- finishBackpackCapture storeIndef
  must "bkpIndef all-indefinite kinds succeed empty"
    (case indefResult of Right [] -> True; _ -> False)
  storeSig <- newBackpackCapture
  recordBackpackUnitKinds storeSig [(False, True), (False, True)]
  sigResult <- finishBackpackCapture storeSig
  must "bkpSigOnly definite signature-only kinds succeed empty"
    (case sigResult of Right [] -> True; _ -> False)
  storeMixed <- newBackpackCapture
  recordBackpackUnitKinds storeMixed [(True, False), (False, True)]
  mixedResult <- finishBackpackCapture storeMixed
  must "bkpSigOnly indefinite plus signature-only kinds succeed empty"
    (case mixedResult of Right [] -> True; _ -> False)
  putStrLn "PASS - backpack concrete omission fails closed (bkpCompileOmit)"
  putStrLn "PASS + backpack signature-only evidence succeeds empty (bkpSigOnly kinds)"
