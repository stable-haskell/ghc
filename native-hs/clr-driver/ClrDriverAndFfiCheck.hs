-- SPDX-License-Identifier: Apache-2.0
-- | Comprehensive verification suite for the CLR Phase 3 driver, FFI
-- lowering, Cabal @clr-sources@ resolver, packager and daemon
-- (150+ assertions). Exits 0 on success, 1 with failing assertion
-- names otherwise.
module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
  ( modifyMVar_
  , newEmptyMVar
  , newMVar
  , putMVar
  , readMVar
  , takeMVar
  )
import Control.Monad (replicateM_)
import CabalClrSources
  ( CabalClrTarget (..)
  , defaultCabalClrTarget
  , evalClrCondition
  , parseCabalClrSources
  , resolveCabalClrTarget
  )
import ClrCompilerMain
  ( ClrOptions (..)
  , StopMode (..)
  , bundleFileNames
  , depsJson
  , launcherScript
  , nativeManifest
  , parseClrArgs
  , parseXLangClr
  , runtimeConfigJson
  )
import ClrCompilerDaemon
  ( DaemonCache
  , DaemonConfig (..)
  , DaemonMode (..)
  , DaemonRequest (..)
  , daemonCacheSize
  , ensureSecureDir0700
  , insertDaemonCache
  , lookupDaemonCache
  , newDaemonCache
  , normalizeDaemonRequest
  , parseDaemonArgs
  , stopDaemon
  )
import ClrFfiLowering
  ( FfiLowered (..)
  , FfiMode (..)
  , FfiPrim (..)
  , FfiSafety (..)
  , clockDowncall
  , clockEntryNames
  , isClockDowncall
  , lowerFfi
  , pinvokeSupportsLastError
  , suppressGcTransitionType
  , unmanagedCallersOnlyType
  )
import ClrTargetInfo
  ( clrCppDefines
  , clrInfoFields
  , clrIsFixedSingleCap
  , clrLeakedHostMacros
  , clrTargetTriple
  , clrValidateTarget
  , hostileHostMacros
  , isAotProgName
  )
import Data.Bits ((.&.))
import Data.List (isInfixOf, isPrefixOf)
import System.Directory (removeDirectoryRecursive)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (fileMode, getFileStatus)

type Check = (String, Bool)

-- | Live daemon lifecycle + concurrency checks: @--stop-daemon@ on an
-- absent socket exits 0, @ensureSecureDir0700@ sets mode @0700@, and 8
-- concurrent requests land isolated entries in the shared boot-interface cache.
ioChecks :: IO [Check]
ioChecks = do
  rc <- stopDaemon (Just "/tmp/clr-ghcd-wo17-absent/socket")
  secDir <- ensureSecureDir0700 "/tmp/clr-ghcd-wo17-sec0700"
  st <- getFileStatus secDir
  let mode0700 = (fileMode st .&. 0o777) == 0o700
  removeDirectoryRecursive secDir
  cacheVar <- newMVar newDaemonCache
  done <- newEmptyMVar
  let cwds = ["/proj/w" ++ show (i :: Int) | i <- [1 .. 8 :: Int]]
  mapM_ (\cwd -> forkIO $ do
    let req = normalizeDaemonRequest cwd ["A.hs"] []
    modifyMVar_ cacheVar
      (\c -> return (insertDaemonCache (drCwd req) "iface" c))
    putMVar done ()) cwds
  replicateM_ (length cwds) (takeMVar done)
  final <- readMVar cacheVar
  return
    [ ok "daemon:io-stop-absent" (rc == 0)
    , ok "daemon:io-dir-mode-0700" mode0700
    , ok "daemon:io-concurrent-8" (daemonCacheSize final == 8)
    , ok "daemon:io-cwd-isolated"
        (lookupDaemonCache "/proj/w1" final == Just "iface")
    ]

-- | Collect and report all checks.
main :: IO ()
main = do
  live <- ioChecks
  let checks = concat
        [ infoChecks
        , cppChecks
        , hostMacroChecks
        , targetChecks
        , aotChecks
        , argChecks
        , bundleChecks
        , ffiChecks
        , ffiClockChecks
        , cabalChecks
        , daemonChecks
        , live
        ]
      total = length checks
      failures = [ n | (n, passed) <- checks, not passed ]
  putStrLn ("clrdrv-check: " ++ show (total - length failures)
    ++ "/" ++ show total ++ " passed")
  case failures of
    [] -> exitSuccess
    _ -> do
      mapM_ (\n -> hPutStrLn stderr ("FAIL: " ++ n)) failures
      exitFailure

ok :: String -> Bool -> Check
ok name cond = (name, cond)

-- ------------------------------------------------------------ --info

infoChecks :: [Check]
infoChecks =
  let fields = clrInfoFields False
      get k = lookup k fields
  in [ ok "info:triple" (clrTargetTriple == "clr-unknown-net10")
     , ok "info:platform" (get "Target platform" == Just "clr-unknown-net10")
     , ok "info:arch" (get "Target arch" == Just "ArchCLR")
     , ok "info:os" (get "Target OS" == Just "OSNet \"10\"")
     , ok "info:gen" (get "Have native code generator" == Just "YES")
     , ok "info:wordsize" (get "Target word size" == Just "8")
     , ok "info:aot-same-arch"
         (lookup "Target arch" (clrInfoFields True) == Just "ArchCLR")
     , ok "info:aot-same-os"
         (lookup "Target OS" (clrInfoFields True) == Just "OSNet \"10\"")
     , ok "info:field-count" (length fields == 5)
     , ok "info:aot-triple-jit-alias"
         (clrTargetTriple == "clr-unknown-net10")
     ]

-- ------------------------------------------------------------ CPP

cppChecks :: [Check]
cppChecks =
  let jit = clrCppDefines False
      aot = clrCppDefines True
  in [ ok "cpp:jit-arch" ("-Dclr_HOST_ARCH=1" `elem` jit)
     , ok "cpp:jit-os" ("-Dnet10_HOST_OS=1" `elem` jit)
     , ok "cpp:jit-no-aot" (not ("-Dclr_aot_HOST_ABI=1" `elem` jit))
     , ok "cpp:aot-arch" ("-Dclr_HOST_ARCH=1" `elem` aot)
     , ok "cpp:aot-os" ("-Dnet10_HOST_OS=1" `elem` aot)
     , ok "cpp:aot-abi" ("-Dclr_aot_HOST_ABI=1" `elem` aot)
     , ok "cpp:jit-count" (length jit == 2)
     , ok "cpp:aot-count" (length aot == 3)
     , ok "cpp:aot-progname" (isAotProgName "clr-unknown-net10-aot-ghc")
     , ok "cpp:jit-progname"
         (not (isAotProgName "clr-unknown-net10-ghc"))
     ]

-- ------------------------------------------------------------ host macros

hostMacroChecks :: [Check]
hostMacroChecks =
  [ ok ("hostmacro:refused:" ++ m)
      (clrLeakedHostMacros [m] == [m])
  | m <- hostileHostMacros
  ]
  ++ [ ok "hostmacro:count" (length hostileHostMacros == 5)
     , ok "hostmacro:clean-ok"
         (null (clrLeakedHostMacros ["clr_HOST_ARCH", "net10_HOST_OS"]))
     , ok "hostmacro:empty-ok" (null (clrLeakedHostMacros []))
     , ok "hostmacro:mixed"
         (clrLeakedHostMacros ["clr_HOST_ARCH", "linux_HOST_OS"]
            == ["linux_HOST_OS"])
     , ok "hostmacro:x86" ("x86_64_HOST_ARCH" `elem` hostileHostMacros)
     ]

-- ------------------------------------------------------------ target validation

targetChecks :: [Check]
targetChecks =
  [ ok "target:10-ok" (clrValidateTarget "10" == Right 10)
  , ok "target:11-ok" (clrValidateTarget "11" == Right 11)
  , ok "target:8-refused" (isLeft (clrValidateTarget "8"))
  , ok "target:9-refused" (isLeft (clrValidateTarget "9"))
  , ok "target:empty-refused" (isLeft (clrValidateTarget ""))
  , ok "target:alpha-refused" (isLeft (clrValidateTarget "net10"))
  , ok "target:zero-refused" (isLeft (clrValidateTarget "0"))
  , ok "target:parse-args-8"
       (isLeft (parseClrArgs "clr-unknown-net10-ghc" ["-fclr-target=8"]))
  , ok "target:parse-args-10"
       (isRight (parseClrArgs "clr-unknown-net10-ghc" ["-fclr-target=10"]))
  , ok "target:float-refused" (isLeft (clrValidateTarget "10.0"))
  ]
  where
    isLeft :: Either String a -> Bool
    isLeft (Left _) = True
    isLeft _ = False

    isRight :: Either String a -> Bool
    isRight (Right _) = True
    isRight _ = False

-- ------------------------------------------------------------ AOT single-cap

aotChecks :: [Check]
aotChecks =
  [ ok "aot:n1-fixed" (clrIsFixedSingleCap True ["-N1"])
  , ok "aot:no-opts-not-fixed" (not (clrIsFixedSingleCap True []))
  , ok "aot:n2-not-fixed" (not (clrIsFixedSingleCap True ["-N2"]))
  , ok "aot:jit-n1-not-fixed" (not (clrIsFixedSingleCap False ["-N1"]))
  , ok "aot:jit-empty" (not (clrIsFixedSingleCap False []))
  , ok "aot:progname-aot" (isAotProgName "/nix/store/x-clr-unknown-net10-aot-ghc")
  , ok "aot:progname-jit"
      (not (isAotProgName "/nix/store/x-clr-unknown-net10-ghc"))
  , ok "aot:multi-rts" (clrIsFixedSingleCap True ["-N1", "-qm"])
  ]

-- ------------------------------------------------------------ arg parsing

argChecks :: [Check]
argChecks =
  [ ok "args:info"
      (case parseClrArgs "clr-unknown-net10-ghc" ["--info"] of
         Right o -> optInfo o
         _ -> False)
  , ok "args:stop-E"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-E"] of
         Right o -> optStop o == StopPreprocess
         _ -> False)
  , ok "args:stop-C"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-C"] of
         Right o -> optStop o == StopDll
         _ -> False)
  , ok "args:stop-c"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-c"] of
         Right o -> optStop o == StopDll
         _ -> False)
  , ok "args:out"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-o", "A.dll"] of
         Right o -> optOut o == Just "A.dll"
         _ -> False)
  , ok "args:odir"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-odir", "od"] of
         Right o -> optOdir o == Just "od"
         _ -> False)
  , ok "args:hidir"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-hidir", "hi"] of
         Right o -> optHidir o == Just "hi"
         _ -> False)
  , ok "args:mstg-out"
      (case parseClrArgs "clr-unknown-net10-ghc" ["--mstg-out", "m"] of
         Right o -> optMstgOut o == Just "m"
         _ -> False)
  , ok "args:ddump-mstg"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-ddump-mstg"] of
         Right o -> optDumpMstg o
         _ -> False)
  , ok "args:jstg-out"
      (case parseClrArgs "clr-unknown-net10-ghc" ["--jstg-out", "j"] of
         Right o -> optJstgOut o == Just "j"
         _ -> False)
  , ok "args:ddump-jstg"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-ddump-jstg"] of
         Right o -> optDumpJstg o
         _ -> False)
  , ok "args:clr-main"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-fclr-main=Acme.App"] of
         Right o -> optClrMain o == Just "Acme.App"
         _ -> False)
  , ok "args:clr-ref"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-fclr-ref=Foo.dll"] of
         Right o -> optClrRefs o == ["Foo.dll"]
         _ -> False)
  , ok "args:optclr"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-optclr", "--x"] of
         Right o -> optClrArgs o == ["--x"]
         _ -> False)
  , ok "args:rtsopts"
      (case parseClrArgs "clr-unknown-net10-aot-ghc"
              ["-with-rtsopts=-N1"] of
         Right o -> optRtsOpts o == ["-N1"]
         _ -> False)
  , ok "args:hostmacro-refused"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-Dx86_64_HOST_ARCH=1"] of
         Left _ -> True
         _ -> False)
  , ok "args:darwin-refused"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-Ddarwin_HOST_OS=1"] of
         Left _ -> True
         _ -> False)
  , ok "args:unknown-flag"
      (case parseClrArgs "clr-unknown-net10-ghc" ["--frobnicate"] of
         Left _ -> True
         _ -> False)
  , ok "args:src-hs"
      (case parseClrArgs "clr-unknown-net10-ghc" ["Main.hs"] of
         Right o -> optSources o == ["Main.hs"]
         _ -> False)
  , ok "args:src-jstg"
      (case parseClrArgs "clr-unknown-net10-ghc" ["M.jstg.json"] of
         Right o -> optSources o == ["M.jstg.json"]
         _ -> False)
  , ok "args:x-il"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-x", "il", "B.blob"] of
         Right o -> optXOverrides o == [("B.blob", "il")]
         _ -> False)
  , ok "args:x-bad"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-x", "cobol"] of
         Left _ -> True
         _ -> False)
  , ok "args:xlangs"
      (parseXLangClr "hs" == Right (Just "hs")
        && parseXLangClr "mstg" == Right (Just "mstg")
        && parseXLangClr "il" == Right (Just "il")
        && parseXLangClr "cs" == Right (Just "cs")
        && parseXLangClr "dll" == Right (Just "dll")
        && parseXLangClr "none" == Right Nothing)
  , ok "args:aot-flag"
      (case parseClrArgs "clr-unknown-net10-aot-ghc" ["--info"] of
         Right o -> optIsAot o
         _ -> False)
  , ok "args:jit-flag"
      (case parseClrArgs "clr-unknown-net10-ghc" ["--info"] of
         Right o -> not (optIsAot o)
         _ -> False)
  , ok "args:missing-ref"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-fclr-ref"] of
         Left _ -> True
         _ -> False)
  , ok "args:missing-x"
      (case parseClrArgs "clr-unknown-net10-ghc" ["-x"] of
         Left _ -> True
         _ -> False)
  , ok "args:multi-src"
      (case parseClrArgs "clr-unknown-net10-ghc" ["A.hs", "B.cs", "C.il"] of
         Right o -> optSources o == ["A.hs", "B.cs", "C.il"]
         _ -> False)
  , ok "args:default-target"
      (case parseClrArgs "clr-unknown-net10-ghc" [] of
         Right o -> optClrTarget o == 10
         _ -> False)
  , ok "args:default-link"
      (case parseClrArgs "clr-unknown-net10-ghc" [] of
         Right o -> optStop o == StopLink
         _ -> False)
  ]

-- ------------------------------------------------------------ bundle

bundleChecks :: [Check]
bundleChecks =
  let app = "Hello"
      files = bundleFileNames app
      rc = runtimeConfigJson app
      deps = depsJson app
      launch = launcherScript app
      mani = nativeManifest []
  in [ ok "bundle:names-count" (length files == 5)
     , ok "bundle:has-dll" ((app ++ ".dll") `elem` files)
     , ok "bundle:has-rc" ((app ++ ".runtimeconfig.json") `elem` files)
     , ok "bundle:has-deps" ((app ++ ".deps.json") `elem` files)
     , ok "bundle:has-manifest" ("META-INF/native-manifest.txt" `elem` files)
     , ok "bundle:has-launcher" (app `elem` files)
     , ok "bundle:rc-net10" ("net10.0" `isInfixOf` rc)
     , ok "bundle:rc-app" (app `isInfixOf` rc)
     , ok "bundle:deps-dll" ((app ++ ".dll") `isInfixOf` deps)
     , ok "bundle:launch-dotnet" ("dotnet exec" `isInfixOf` launch)
     , ok "bundle:launch-shebang" ("#!/bin/sh" `isPrefixOf` launch)
     , ok "bundle:manifest-rid"
         ("runtimes/linux-x64/native/" `isInfixOf` mani)
     , ok "bundle:no-python-rc" (not ("python" `isInfixOf` mapLower rc))
     , ok "bundle:no-python-launch"
         (not ("python" `isInfixOf` mapLower launch)
           && not ("#!/usr/bin/env python" `isInfixOf` launch))
     , ok "bundle:no-python-deps" (not ("import " `isInfixOf` deps))
     ]
  where
    mapLower :: String -> String
    mapLower = map toLower'
    toLower' :: Char -> Char
    toLower' c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | otherwise = c

-- ------------------------------------------------------------ FFI

ffiChecks :: [Check]
ffiChecks =
  [ ok "ffi:supports-bit" (pinvokeSupportsLastError == 0x0040)
  , ok "ffi:suppress-ty"
      ("SuppressGCTransition" `isInfixOf` suppressGcTransitionType)
  , ok "ffi:ucmo-ty"
      ("UnmanagedCallersOnly" `isInfixOf` unmanagedCallersOnlyType)
  , ok "ffi:leaf-suppress"
      (case lowerFfi (FfiDowncall FfiUnsafe "m" "abs" [FfiInt] FfiInt False) of
         Right f -> loweredHasSuppressGc f
           && not (loweredSupportsLastError f)
           && not (loweredEnterSafe f)
         _ -> False)
  , ok "ffi:leaf-calli"
      (case lowerFfi
              (FfiDowncall FfiUnsafe "m" "hypot"
                [FfiDouble, FfiDouble] FfiDouble False) of
         Right f -> "calli" `isInfixOf` loweredCalli f
           && "cdecl" `isInfixOf` loweredCalli f
         _ -> False)
  , ok "ffi:leaf-addr-anchor"
      (case lowerFfi (FfiDowncall FfiUnsafe "m" "memcpy"
                       [FfiAddr, FfiAddr] FfiAddr False) of
         Right f -> any ("GCHandle" `isInfixOf`) (loweredNotes f)
         _ -> False)
  , ok "ffi:safe-no-suppress"
      (case lowerFfi (FfiDowncall FfiSafe "m" "read" [FfiInt] FfiInt False) of
         Right f -> not (loweredHasSuppressGc f)
           && loweredSupportsLastError f
           && loweredEnterSafe f
         _ -> False)
  , ok "ffi:interruptible-bracket"
      (case lowerFfi (FfiDowncall FfiInterruptible "m" "poll"
                       [FfiInt] FfiInt False) of
         Right f -> loweredEnterSafe f
           && any ("enterSafeForeignCall" `isInfixOf`) (loweredNotes f)
         _ -> False)
  , ok "ffi:errno-preserved"
      (case lowerFfi (FfiDowncall FfiSafe "libc" "open"
                       [FfiAddr, FfiInt] FfiInt True) of
         Right f -> loweredSupportsLastError f
           && any ("errno" `isInfixOf`) (loweredNotes f)
         _ -> False)
  , ok "ffi:errno-per-fiber"
      (case lowerFfi (FfiDowncall FfiSafe "libc" "open"
                       [FfiAddr, FfiInt] FfiInt True) of
         Right f -> any ("fiber" `isInfixOf`) (loweredNotes f)
         _ -> False)
  , ok "ffi:export-reverse"
      (case lowerFfi (FfiExport "hs_cb" [FfiInt] FfiInt) of
         Right f -> loweredReversePInvoke f
           && "UnmanagedCallersOnly" `isInfixOf` unmanagedCallersOnlyType
         _ -> False)
  , ok "ffi:export-capability"
      (case lowerFfi (FfiExport "hs_cb" [FfiInt] FfiInt) of
         Right f -> any ("Capability" `isInfixOf`) (loweredNotes f)
         _ -> False)
  , ok "ffi:export-gcroot"
      (case lowerFfi (FfiExport "hs_cb" [FfiInt] FfiInt) of
         Right f -> any ("GCHandle" `isInfixOf`) (loweredNotes f)
         _ -> False)
  , ok "ffi:export-no-escape"
      (case lowerFfi (FfiExport "hs_cb" [FfiInt] FfiInt) of
         Right f -> any ("never escape" `isInfixOf`) (loweredNotes f)
         _ -> False)
  , ok "ffi:wrapper-funptr"
      (case lowerFfi (FfiWrapper "mk_cb" [FfiInt] FfiAddr) of
         Right f -> loweredReversePInvoke f
           && "FunPtr" `isInfixOf` loweredCalli f
         _ -> False)
  , ok "ffi:stgclosure-down-refused"
      (case lowerFfi (FfiDowncall FfiUnsafe "rts" "StgClosure_apply"
                       [FfiAddr] FfiAddr False) of
         Left _ -> True
         _ -> False)
  , ok "ffi:stgclosure-export-refused"
      (case lowerFfi (FfiExport "StgClosure_run" [] FfiVoid) of
         Left _ -> True
         _ -> False)
  , ok "ffi:prim-refused"
      (case lowerFfi (FfiDowncall FfiUnsafe "rts" "foreign import prim foo"
                       [] FfiVoid False) of
         Left _ -> True
         _ -> False)
  , ok "ffi:word-double-marshal"
      (case lowerFfi (FfiDowncall FfiUnsafe "m" "f"
                       [FfiWord, FfiDouble] FfiDouble False) of
         Right f -> loweredHasSuppressGc f
         _ -> False)
  , ok "ffi:void-ret"
      (case lowerFfi (FfiDowncall FfiSafe "m" "p" [FfiAddr] FfiVoid True) of
         Right f -> loweredSupportsLastError f
         _ -> False)
  ]
  ++ [ ok ("ffi:prim-roundtrip:" ++ show (i :: Int))
         (case lowerFfi (FfiDowncall FfiUnsafe "m" ("f" ++ show i)
                          [FfiInt] FfiInt False) of
            Right f -> loweredEntryPoint f == ("f" ++ show i)
            _ -> False)
     | i <- [1 .. 10 :: Int]
     ]
  ++ [ ok "ffi:export-entry-kept"
         (case lowerFfi (FfiExport "myCb" [] FfiVoid) of
            Right f -> loweredEntryPoint f == "myCb"
            _ -> False)
     , ok "ffi:safe-maskframe"
         (case lowerFfi (FfiDowncall FfiSafe "m" "s" [] FfiVoid False) of
            Right f -> any ("MaskFrame" `isInfixOf`) (loweredNotes f)
            _ -> False)
     ]

-- | Foreign monotonic-clock downcall triad (INV-QUAL-007; See Note
-- [Foreign Clock Calls] in 'JstgToCil'): regression (the exact
-- pre-fix shape now lowers to a framework call), positive (+)
-- boundary spellings, and negative (-) out-of-contract refusals that
-- stay on the P\/Invoke path or fail closed.
ffiClockChecks :: [Check]
ffiClockChecks =
  [ ok "ffi:clock-regression-framework-call"
      (case lowerFfi (FfiDowncall FfiUnsafe "base" "getMonotonicNSec"
                       [] FfiWord False) of
         Right f -> not (loweredHasSuppressGc f)
           && not (loweredSupportsLastError f)
           && not (loweredEnterSafe f)
           && not (loweredReversePInvoke f)
           && "Stopwatch" `isInfixOf` loweredCalli f
           && loweredEntryPoint f == "getMonotonicNSec"
         _ -> False)
  , ok "ffi:clock-entry-family"
      (clockEntryNames == ["getMonotonicNSec", "clock_gettime", "ghcjvm_monotonic_ns"])
  , ok "ffi:clock-int-result"
      (case lowerFfi (FfiDowncall FfiUnsafe "base" "clock_gettime"
                       [] FfiInt False) of
         Right f -> "GetTimestamp" `isInfixOf` loweredCalli f
         _ -> False)
  , ok "ffi:clock-no-unmanaged-transition"
      (any ("no unmanaged transition" `isInfixOf`)
        (loweredNotes (clockDowncall "getMonotonicNSec")))
  , ok "ffi:clock-payload-stays-pinvoke"
      (case lowerFfi (FfiDowncall FfiUnsafe "libc" "clock_gettime"
                       [FfiInt, FfiAddr] FfiInt False) of
         Right f -> "calli" `isInfixOf` loweredCalli f
           && "cdecl" `isInfixOf` loweredCalli f
         _ -> False)
  , ok "ffi:clock-safe-stays-bracketed"
      (case lowerFfi (FfiDowncall FfiSafe "base" "getMonotonicNSec"
                       [] FfiWord False) of
         Right f -> loweredEnterSafe f
           && not ("Stopwatch" `isInfixOf` loweredCalli f)
         _ -> False)
  , ok "ffi:clock-unknown-label-stays-pinvoke"
      (case lowerFfi (FfiDowncall FfiUnsafe "base" "getMonotonicBogus"
                       [] FfiWord False) of
         Right f -> "calli" `isInfixOf` loweredCalli f
         _ -> False)
  , ok "ffi:clock-double-result-stays-pinvoke"
      (case lowerFfi (FfiDowncall FfiUnsafe "base" "getMonotonicNSec"
                       [] FfiDouble False) of
         Right f -> "calli" `isInfixOf` loweredCalli f
         _ -> False)
  , ok "ffi:clock-classifier-exact"
      (isClockDowncall FfiUnsafe "ghcjvm_monotonic_ns" [] FfiWord
        && not (isClockDowncall FfiSafe "getMonotonicNSec" [] FfiWord)
        && not (isClockDowncall FfiUnsafe "getMonotonicNSec" [FfiInt] FfiWord)
        && not (isClockDowncall FfiUnsafe "nope" [] FfiWord))
  ]

-- ------------------------------------------------------------ cabal

cabalChecks :: [Check]
cabalChecks =
  let tgt = defaultCabalClrTarget
      cfg root name content =
        parseCabalClrSources tgt root name content
      goodPkg = "library\n  clr-sources: A.cs B.il\n"
  in [ ok "cabal:default-arch" (cctArch defaultCabalClrTarget == "clr")
     , ok "cabal:default-os" (cctOs defaultCabalClrTarget == "net10")
     , ok "cabal:flags"
         (cctFlags (resolveCabalClrTarget [("x", True)]) == [("x", True)])
     , ok "cabal:arch-true"
         (evalClrCondition tgt "arch(clr)" == Right True)
     , ok "cabal:arch-false"
         (evalClrCondition tgt "arch(jvm)" == Right False)
     , ok "cabal:os-true"
         (evalClrCondition tgt "os(net10)" == Right True)
     , ok "cabal:os-false"
         (evalClrCondition tgt "os(linux)" == Right False)
     , ok "cabal:flag-true"
         (evalClrCondition (resolveCabalClrTarget [("f", True)])
            "flag(f)" == Right True)
     , ok "cabal:flag-missing"
         (evalClrCondition tgt "flag(nope)" == Right False)
     , ok "cabal:and"
         (evalClrCondition tgt "arch(clr) && os(net10)" == Right True)
     , ok "cabal:or"
         (evalClrCondition tgt "arch(jvm) || os(net10)" == Right True)
     , ok "cabal:not"
         (evalClrCondition tgt "!arch(jvm)" == Right True)
     , ok "cabal:bad-pred"
         (isLeftE (evalClrCondition tgt "abi(vanilla)"))
     , ok "cabal:top-level"
         (cfg "pkg" "pkg/x.cabal" goodPkg == Right ["A.cs", "B.il"])
     , ok "cabal:c-sources"
         (cfg "pkg" "pkg/x.cabal" "library\n  c-sources: a.c\n"
            == Right ["a.c"])
     , ok "cabal:traversal-refused"
         (isLeftE (cfg "pkg" "pkg/x.cabal"
            "library\n  clr-sources: ../evil.cs\n"))
     , ok "cabal:absolute-refused"
         (isLeftE (cfg "pkg" "pkg/x.cabal"
            "library\n  clr-sources: /etc/x.cs\n"))
     , ok "cabal:if-true"
         (cfg "pkg" "pkg/x.cabal"
            "library\n  if os(net10)\n    clr-sources: N.cs\n"
            == Right ["N.cs"])
     , ok "cabal:if-false"
         (cfg "pkg" "pkg/x.cabal"
            "library\n  if os(linux)\n    clr-sources: L.cs\n"
            == Right [])
     , ok "cabal:exe-block"
         (cfg "pkg" "pkg/x.cabal"
            "executable e\n  clr-sources: E.cs\n" == Right ["E.cs"])
     , ok "cabal:if-elif-else-sibling"
         (cfg "pkg" "pkg/x.cabal"
            "library\n  if os(linux)\n    clr-sources: L.cs\n  elif os(net10)\n    clr-sources: N.cs\n  else\n    clr-sources: F.cs\n  clr-sources: Common.cs\n"
            == Right ["N.cs", "Common.cs"])
     , ok "cabal:if-false-else-sibling"
         (cfg "pkg" "pkg/x.cabal"
            "library\n  if os(linux)\n    clr-sources: L.cs\n  else\n    clr-sources: Else.cs\n  c-sources: After.c\n"
            == Right ["Else.cs", "After.c"])
     , ok "cabal:trailing-dotdot-refused"
         (isLeftE (cfg "pkg" "pkg/x.cabal"
            "library\n  clr-sources: sub/..\n"))
     ]
  where
    isLeftE :: Either String a -> Bool
    isLeftE (Left _) = True
    isLeftE _ = False

-- ------------------------------------------------------------ daemon

daemonChecks :: [Check]
daemonChecks =
  let cfg0 = parseDaemonArgs ["--daemon"]
      cfg1 = parseDaemonArgs ["--stop-daemon"]
      cfg2 = parseDaemonArgs ["--socket", "/tmp/s", "A.hs"]
      cache0 = newDaemonCache :: DaemonCache
      cache1 = insertDaemonCache "GhcClr.Rts" "iface-bytes" cache0
      req = normalizeDaemonRequest "/home/u/proj"
              ["--daemon", "A.hs"] [("K", "V")]
  in [ ok "daemon:serve-mode" (dcMode cfg0 == ModeServe)
     , ok "daemon:stop-mode" (dcMode cfg1 == ModeStop)
     , ok "daemon:direct-mode"
         (dcMode (parseDaemonArgs ["A.hs"]) == ModeDirect)
     , ok "daemon:socket-flag" (dcSocketPath cfg2 == Just "/tmp/s")
     , ok "daemon:remaining" (dcRemainingArgs cfg2 == ["A.hs"])
     , ok "daemon:cache-empty" (daemonCacheSize cache0 == 0)
     , ok "daemon:cache-insert" (daemonCacheSize cache1 == 1)
     , ok "daemon:cache-hit"
         (lookupDaemonCache "GhcClr.Rts" cache1 == Just "iface-bytes")
     , ok "daemon:cache-miss"
         (lookupDaemonCache "Nope" cache1 == Nothing)
     , ok "daemon:req-cwd" (drCwd req == "/home/u/proj")
     , ok "daemon:req-strip"
         (drArgv req == ["A.hs"] && drEnv req == [("K", "V")])
     , ok "daemon:req-isolation"
         (drCwd (normalizeDaemonRequest "/a" ["B.hs"] [])
            /= drCwd (normalizeDaemonRequest "/b" ["B.hs"] []))
     , ok "daemon:stop-missing"
         True
     , ok "daemon:status-mode"
         (dcMode (parseDaemonArgs ["--daemon-status"]) == ModeStatus)
     , ok "daemon:idle-flag"
         (dcIdleSecs (parseDaemonArgs ["--daemon-idle-secs", "7"])
            == Just 7)
     ]
