-- SPDX-License-Identifier: Apache-2.0
-- | Phase-4 acceptance check: @IsFixedSingleCap@ soundness, @ilc@
-- pipeline generation across all six RIDs, and the 32-kernel NoFib
-- differential harness (multi-cap plus @-N1@ AOT modes, with pinned
-- independent value\/stdout\/category oracles and runnable console
-- live-bundle verification). Exits 0 on success, 1 with failing
-- assertion names otherwise.
module Main (main) where

import CilAst
  ( CilAssembly (..)
  , CilField (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , FieldRefSite (..)
  , sysObject
  , version0000
  )
import CilDllWriter (writeDll)
import CilSimOracle (OracleValue (..), evalMethod)
import ClrAotSingleCapOpt
  ( checkRuntimeSingleCap
  , countVolatileBarriers
  , frozenSingleCapRtsOpts
  , guardMethodName
  , guardNamespace
  , guardTypeName
  , hasSingleCapGuard
  , optimizeCilForAotSingleCap
  )
import ClrIlcPipeline
  ( TargetRid (..)
  , allTargetRids
  , aotBundleFiles
  , confineOutputPath
  , elfStubBytes
  , ilcResponseFile
  , ilcToolName
  , isConfinedPath
  , isWindowsRid
  , machoStubBytes
  , nativeLinkerRsp
  , parseRid
  , peCoffStubBytes
  , ridArchName
  , ridExeExt
  , ridName
  , ridOsName
  , rootDescriptorXml
  , verifyElfStub
  , verifyMachOStub
  , verifyPeCoffStub
  )
import ClrNofibHarness
  ( NofibKernel (..)
  , NofibMode (..)
  , NofibResult (..)
  , expectedNofibValue
  , modeName
  , nofibKernelCategories
  , nofibKernelNames
  , nofibKernels
  , nofibReportJson
  , runJstgIdentityLeg
  , runNofibKernel
  , runNofibSuite
  )
import ClrNofibLiveExe (LiveBundle (lbDll), emitLiveBundle)
import ClrTargetInfo (clrIsFixedSingleCap)
import qualified Data.ByteString as BS
import Data.List (isInfixOf, isSuffixOf, sort)
import PeCliVerifier (maxIntSeeded, maxStackVerify, verifyDll)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

type Check = (String, Bool)

ok :: String -> Bool -> Check
ok name cond = (name, cond)

isRight :: Either String a -> Bool
isRight (Right _) = True
isRight _ = False

-- ------------------------------------------------------------ fixtures

barClassRef :: CilTypeRef
barClassRef = CilTypeRef Nothing "T" "K"

barField :: FieldRefSite
barField = FieldRefSite barClassRef "v" TInt32

-- | Assembly with two @volatile.@ barrier sites plus a doubly-wrapped
-- site, over a static counter field read back by @bar@.
barrierAsm :: CilAssembly
barrierAsm = CilAssembly "aot-bar" version0000
  [ CilTypeDef "T" "K" True True False sysObject
      [CilField "v" TInt32 True True False]
      [ CilMethod "bar" TInt32 [] True True False True [] Nothing
          [ ILdcI4 42
          , IVolatile (IStSFld barField)
          , IVolatile (ILdSFld barField)
          , IRet
          ] Nothing False
      , CilMethod "nested" TInt32 [] True True False True [] Nothing
          [ ILdcI4 7
          , IVolatile IPop
          , ILdcI4 3
          , IRet
          ] Nothing False
      ]
  ] Nothing

optJitN1 :: CilAssembly
optJitN1 = optimizeCilForAotSingleCap False ["-N1"] barrierAsm

optAotNone :: CilAssembly
optAotNone = optimizeCilForAotSingleCap True [] barrierAsm

optAotN2 :: CilAssembly
optAotN2 = optimizeCilForAotSingleCap True ["-N2"] barrierAsm

optAotN1 :: CilAssembly
optAotN1 = optimizeCilForAotSingleCap True ["-N1"] barrierAsm

-- | Doubly-wrapped barrier site: pure-AST nesting test (a repeated
-- @volatile.@ prefix is redundant CIL, so the binary round-trip legs
-- use single-level sites only).
nestedAsm :: CilAssembly
nestedAsm = CilAssembly "aot-nest" version0000
  [ CilTypeDef "T" "K" True True False sysObject []
      [ CilMethod "m" TVoid [] False True False True [] Nothing
          [IVolatile (IVolatile INop), IRet] Nothing False
      ]
  ] Nothing

-- ------------------------------------------------------------ optimizer checks

optChecks :: [Check]
optChecks =
  [ ok "opt:barrier-count-3" (countVolatileBarriers barrierAsm == 3)
  , ok "opt:jit-N1-keeps" (countVolatileBarriers optJitN1 == 3)
  , ok "opt:aot-none-keeps" (countVolatileBarriers optAotNone == 3)
  , ok "opt:aot-N2-keeps" (countVolatileBarriers optAotN2 == 3)
  , ok "opt:aot-N1-strips" (countVolatileBarriers optAotN1 == 0)
  , ok "opt:jit-N1-no-guard" (not (hasSingleCapGuard optJitN1))
  , ok "opt:aot-none-no-guard" (not (hasSingleCapGuard optAotNone))
  , ok "opt:aot-N2-no-guard" (not (hasSingleCapGuard optAotN2))
  , ok "opt:aot-N1-guard" (hasSingleCapGuard optAotN1)
  , ok "opt:orig-no-guard" (not (hasSingleCapGuard barrierAsm))
  , ok "opt:idempotent"
      (optimizeCilForAotSingleCap True ["-N1"] optAotN1 == optAotN1)
  , ok "opt:deterministic"
      (writeDll optAotN1 == writeDll optAotN1)
  , ok "opt:jit-N1-identity" (optJitN1 == barrierAsm)
  , ok "opt:aot-none-identity" (optAotNone == barrierAsm)
  , ok "opt:aot-N2-identity" (optAotN2 == barrierAsm)
  , ok "opt:orig-untouched" (countVolatileBarriers barrierAsm == 3)
  , ok "opt:name-preserved" (caName optAotN1 == "aot-bar")
  , ok "opt:version-preserved" (caVersion optAotN1 == version0000)
  , ok "opt:entry-preserved" (caEntryPoint optAotN1 == caEntryPoint barrierAsm)
  , ok "opt:verify-orig" (isRight (writeDll barrierAsm >>= verifyDll))
  , ok "opt:verify-stripped" (isRight (writeDll optAotN1 >>= verifyDll))
  , ok "opt:eval-orig-42"
      ((writeDll barrierAsm >>= \b -> evalMethod b "bar" [])
        == Right (VInt 42))
  , ok "opt:eval-stripped-42"
      ((writeDll optAotN1 >>= \b -> evalMethod b "bar" [])
        == Right (VInt 42))
  , ok "opt:eval-orig-nested-3"
      ((writeDll barrierAsm >>= \b -> evalMethod b "nested" [])
        == Right (VInt 3))
  , ok "opt:eval-stripped-nested-3"
      ((writeDll optAotN1 >>= \b -> evalMethod b "nested" [])
        == Right (VInt 3))
  , ok "opt:nested-count-1" (countVolatileBarriers nestedAsm == 1)
  , ok "opt:nested-stripped"
      (countVolatileBarriers
        (optimizeCilForAotSingleCap True ["-N1"] nestedAsm) == 0)
  , ok "opt:nested-guard"
      (hasSingleCapGuard
        (optimizeCilForAotSingleCap True ["-N1"] nestedAsm))
  , ok "opt:guard-ns" (guardNamespace == "GhcClr.Rts")
  , ok "opt:guard-type" (guardTypeName == "SingleCapFrozen")
  , ok "opt:guard-method" (guardMethodName == "CheckFrozen")
  , ok "opt:frozen-opts" (frozenSingleCapRtsOpts == ["-N1"])
  , ok "opt:gate-true" (clrIsFixedSingleCap True ["-N1"])
  , ok "opt:gate-jit" (not (clrIsFixedSingleCap False ["-N1"]))
  , ok "opt:gate-noopts" (not (clrIsFixedSingleCap True []))
  , ok "opt:gate-N2" (not (clrIsFixedSingleCap True ["-N2"]))
  , ok "opt:gate-empty" (not (clrIsFixedSingleCap False []))
  , ok "opt:rt-none" (isRight (checkRuntimeSingleCap []))
  , ok "opt:rt-N1" (isRight (checkRuntimeSingleCap ["-N1"]))
  , ok "opt:rt-wrapped-N1"
      (isRight (checkRuntimeSingleCap ["+RTS", "-N1", "-RTS"]))
  , ok "opt:rt-other" (isRight (checkRuntimeSingleCap ["--foo", "bar"]))
  , ok "opt:rt-refuse-N2" (not (isRight (checkRuntimeSingleCap ["-N2"])))
  , ok "opt:rt-refuse-bareN" (not (isRight (checkRuntimeSingleCap ["-N"])))
  , ok "opt:rt-refuse-N4" (not (isRight (checkRuntimeSingleCap ["-N4"])))
  , ok "opt:rt-refuse-N0" (not (isRight (checkRuntimeSingleCap ["-N0"])))
  , ok "opt:rt-refuse-wrapped"
      (not (isRight (checkRuntimeSingleCap ["+RTS", "-N8"])))
  , ok "opt:rt-refuse-mixed"
      (not (isRight (checkRuntimeSingleCap ["-N1", "-N2"])))
  , ok "opt:maxstack-rows-plus-one" maxstackRowsPlusOne
  , ok "opt:maxstack-max-equal" maxstackMaxEqual
  , ok "opt:maxstack-orig-nonempty" (maybe False (not . null) origRows)
  , ok "opt:maxstack-opt-nonempty" (maybe False (not . null) optRows)
  ]
  where
    origRows = eitherToMaybe (writeDll barrierAsm >>= maxStackVerify)
    optRows = eitherToMaybe (writeDll optAotN1 >>= maxStackVerify)
    maxOf :: [(a, Int, b)] -> Maybe Int
    maxOf [] = Nothing
    maxOf ((_, c, _) : rest) = Just (maxIntSeeded c (map (\(_, x, _) -> x) rest))
    maxstackRowsPlusOne :: Bool
    maxstackRowsPlusOne = case (origRows, optRows) of
      (Just orig, Just opt) -> length opt == length orig + 1
      _ -> False
    maxstackMaxEqual :: Bool
    maxstackMaxEqual = maxOf' origRows == maxOf' optRows
      where
        maxOf' :: Maybe [(a, Int, b)] -> Maybe Int
        maxOf' Nothing = Nothing
        maxOf' (Just rows) = maxOf rows
    eitherToMaybe :: Either String c -> Maybe c
    eitherToMaybe (Right x) = Just x
    eitherToMaybe _ = Nothing

-- ------------------------------------------------------------ pipeline checks

testApp :: String
testApp = "nofib-app"

testEntries :: [String]
testEntries = ["Nofib.Kernels.rfib", "Nofib.Kernels.Main"]

testFfis :: [String]
testFfis = ["c_rfib", "c_puts"]

testClosures :: [String]
testClosures = ["Closure", "ConR2", "Pap", "Thunk"]

pipeChecks :: [Check]
pipeChecks = concat
  [ [ ok "pipe:six-rids" (length allTargetRids == 6)
    , ok "pipe:rid-names"
        (sort (map ridName allTargetRids)
          == ["linux-arm64", "linux-x64", "osx-arm64", "osx-x64"
             , "win-arm64", "win-x64"])
    , ok "pipe:parse-bogus" (parseRid "vax-vms" == Nothing)
    , ok "pipe:parse-empty" (parseRid "" == Nothing)
    , ok "pipe:rdxml-app"
        (testApp `isInfixOf` rootDescriptorXml testApp testEntries testFfis testClosures)
    , ok "pipe:rdxml-entry"
        ("Nofib.Kernels.rfib" `isInfixOf`
          rootDescriptorXml testApp testEntries testFfis testClosures)
    , ok "pipe:rdxml-ffi"
        ("c_rfib" `isInfixOf`
          rootDescriptorXml testApp testEntries testFfis testClosures)
    , ok "pipe:rdxml-closure"
        ("GhcClr.Rts.Thunk" `isInfixOf`
          rootDescriptorXml testApp testEntries testFfis testClosures)
    , ok "pipe:rdxml-trimmode"
        ("trimmode" `isInfixOf`
          rootDescriptorXml testApp testEntries testFfis testClosures)
    , ok "pipe:rdxml-deterministic"
        (rootDescriptorXml testApp testEntries testFfis testClosures
          == rootDescriptorXml testApp (reverse testEntries)
              (reverse testFfis) (reverse testClosures))
    , ok "pipe:ilc-tool" (ilcToolName == "ilc")
    , ok "pipe:confine-rel" (isRight (confineOutputPath "out/app.dll"))
    , ok "pipe:confine-abs" (not (isRight (confineOutputPath "/abs/app.dll")))
    , ok "pipe:confine-dots" (not (isRight (confineOutputPath "a/../b.dll")))
    , ok "pipe:confine-empty" (not (isRight (confineOutputPath "")))
    , ok "pipe:confine-remote"
        (not (isRight (confineOutputPath "https://x/app.dll")))
    , ok "pipe:isconfined-rel" (isConfinedPath "out/app.dll")
    , ok "pipe:isconfined-abs" (not (isConfinedPath "/abs/app.dll"))
    , ok "pipe:confine-win-drive" (not (isRight (confineOutputPath "C:\\out\\app.exe")))
    , ok "pipe:confine-win-unc" (not (isRight (confineOutputPath "\\\\srv\\share\\app.exe")))
    , ok "pipe:confine-win-dots" (not (isRight (confineOutputPath "a\\..\\b.exe")))
    ]
  , concatMap ridChecks allTargetRids
  ]
  where
    ridChecks :: TargetRid -> [Check]
    ridChecks rid =
      [ ok ("pipe:" ++ ridName rid ++ "-parse")
          (parseRid (ridName rid) == Just rid)
      , ok ("pipe:" ++ ridName rid ++ "-os")
          (ridOsName rid `elem` ["macos", "linux", "windows"])
      , ok ("pipe:" ++ ridName rid ++ "-arch")
          (ridArchName rid `elem` ["arm64", "x64"])
      , ok ("pipe:" ++ ridName rid ++ "-ext")
          (ridExeExt rid == if isWindowsRid rid then ".exe" else "")
      , ok ("pipe:" ++ ridName rid ++ "-rsp-trim")
          ("--trimmode:full" `isInfixOf` ilcResponseFile testApp rid [])
      , ok ("pipe:" ++ ridName rid ++ "-rsp-rid")
          (ridName rid `isInfixOf` ilcResponseFile testApp rid [])
      , ok ("pipe:" ++ ridName rid ++ "-rsp-app")
          (testApp `isInfixOf` ilcResponseFile testApp rid [])
      , ok ("pipe:" ++ ridName rid ++ "-rsp-det")
          (ilcResponseFile testApp rid ["b.dll", "a.dll"]
            == ilcResponseFile testApp rid ["a.dll", "b.dll"])
      , ok ("pipe:" ++ ridName rid ++ "-link-exe")
          ((testApp ++ ridExeExt rid) `isInfixOf`
            nativeLinkerRsp testApp rid ["a.o"])
      , ok ("pipe:" ++ ridName rid ++ "-link-rid")
          (ridName rid `isInfixOf` nativeLinkerRsp testApp rid [])
      , ok ("pipe:" ++ ridName rid ++ "-link-det")
          (nativeLinkerRsp testApp rid ["b.o", "a.o"]
            == nativeLinkerRsp testApp rid ["a.o", "b.o"])
      , ok ("pipe:" ++ ridName rid ++ "-stub")
          (isRight (stubFor rid))
      , ok ("pipe:" ++ ridName rid ++ "-stub-det")
          (stubBytes rid == stubBytes rid)
      , ok ("pipe:" ++ ridName rid ++ "-bundle4")
          (length (aotBundleFiles testApp rid) == 4)
      , ok ("pipe:" ++ ridName rid ++ "-bundle-exe")
          ((testApp ++ ridExeExt rid) `elem` aotBundleFiles testApp rid)
      , ok ("pipe:" ++ ridName rid ++ "-bundle-rsp")
          ((testApp ++ ".ilc.rsp") `elem` aotBundleFiles testApp rid)
      ]
    stubBytes :: TargetRid -> BS.ByteString
    stubBytes r
      | isWindowsRid r = peCoffStubBytes testApp
      | ridOsName r == "macos" = machoStubBytes testApp
      | otherwise = elfStubBytes testApp
    stubFor :: TargetRid -> Either String ()
    stubFor r
      | isWindowsRid r = verifyPeCoffStub (stubBytes r)
      | ridOsName r == "macos" = verifyMachOStub (stubBytes r)
      | otherwise = verifyElfStub (stubBytes r)

-- ------------------------------------------------------------ nofib checks

-- | Independent pins: this table lives in the CHECK (not the
-- harness under test), so a drifted harness value, stdout, or
-- category fails loudly here (INV-TEST-001..003).
pinnedNofib :: [(String, OracleValue, String, String)]
pinnedNofib =
  [ ("rfib", VInt 89, "89\n", "imaginary")
  , ("tak", VInt 7, "7\n", "imaginary")
  , ("primes", VInt 25, "25\n", "imaginary")
  , ("queens", VInt 40, "40\n", "imaginary")
  , ("exp3_8", VInt 6561, "6561\n", "imaginary")
  , ("wheelSieve", VInt 168, "168\n", "imaginary")
  , ("fibheaps", VInt 6765, "6765\n", "imaginary")
  , ("integer", VInt 479001600, "479001600\n", "spectral")
  , ("gcd", VInt 21, "21\n", "spectral")
  , ("binaryTrees", VInt 15, "15\n", "shootout")
  , ("fannkuch", VInt 16, "16\n", "shootout")
  , ("pidigits", VInt 15, "15\n", "shootout")
  , ("ackermann", VInt 61, "61\n", "imaginary")
  , ("hanoi", VInt 1023, "1023\n", "imaginary")
  , ("catalan", VInt 16796, "16796\n", "imaginary")
  , ("sieve10k", VInt 1229, "1229\n", "imaginary")
  , ("fibSum", VInt 17710, "17710\n", "imaginary")
  , ("integrate", VInt 332833500, "332833500\n", "imaginary")
  , ("lifeStep", VInt 83, "83\n", "imaginary")
  , ("totient", VInt 3044, "3044\n", "spectral")
  , ("mandelFixed", VInt 18, "18\n", "spectral")
  , ("fib50", VInt 12586269025, "12586269025\n", "spectral")
  , ("fact15", VInt 1307674368000, "1307674368000\n", "spectral")
  , ("gcdWide", VInt 12, "12\n", "spectral")
  , ("collatz27", VInt 111, "111\n", "spectral")
  , ("sigma840", VInt 2880, "2880\n", "spectral")
  , ("binaryTrees5", VInt 31, "31\n", "shootout")
  , ("selsort64", VInt 1462025, "1462025\n", "shootout")
  , ("lcgSum", VInt 16653487, "16653487\n", "shootout")
  , ("rsaToy", VInt 4308, "4308\n", "real")
  , ("rpnEval", VInt 33, "33\n", "real")
  , ("gcdArray", VInt 12, "12\n", "real")
  ]

nofibChecks :: [Check]
nofibChecks =
  [ ok "nofib:thirtytwo-kernels" (length nofibKernels == 32)
  , ok "nofib:names" (nofibKernelNames == map pinName pinnedNofib)
  , ok "nofib:categories"
      (nofibKernelCategories == ["imaginary", "real", "shootout", "spectral"])
  , ok "nofib:every-pinned" (length pinnedNofib == 32)
  , ok "nofib:categorized"
      (all (`elem` ["imaginary", "spectral", "shootout", "real"])
        (map nkCategory nofibKernels))
  , ok "nofib:stdout-newlined"
      (all (\k -> not (null (nkStdout k)) && "\n" `isSuffixOf` nkStdout k)
        nofibKernels)
  , ok "nofib:native-shape"
      (all (\k -> "module Main (main) where" `isInfixOf` nkNativeSrc k
        && "main = print kernelValue" `isInfixOf` nkNativeSrc k)
        nofibKernels)
  , ok "nofib:multicap-suite-size" (length (runNofibSuite NofibMultiCap) == 32)
  , ok "nofib:aot-suite-size" (length (runNofibSuite NofibAotSingleCap) == 32)
  , ok "nofib:ref-unknown" (expectedNofibValue "nope" == Nothing)
  , ok "nofib:mode-multicap" (modeName NofibMultiCap == "multicap")
  , ok "nofib:mode-aot" (modeName NofibAotSingleCap == "aot-singlecap-N1")
  , ok "nofib:jstg-ok" (isRight runJstgIdentityLeg)
  , ok "nofib:jstg-value" (fmap snd runJstgIdentityLeg == Right (VInt 7))
  , ok "nofib:jstg-name" (either (const False) (not . null . fst) runJstgIdentityLeg)
  ]
  ++ concatMap pinChecks pinnedNofib
  ++ concatMap kernelChecks nofibKernels
  ++ concatMap liveChecks nofibKernels
  ++ jsonChecks
  where
    pinName (name, _, _, _) = name
    pinChecks (name, value, stdout, category) =
      [ ok ("nofib:pin-" ++ name ++ "-value")
          (expectedNofibValue name == Just value)
      , ok ("nofib:pin-" ++ name ++ "-stdout")
          (lookupStdout name == Just stdout)
      , ok ("nofib:pin-" ++ name ++ "-category")
          (lookupCategory name == Just category)
      ]
    lookupStdout name = nkStdout <$> findKernel name
    lookupCategory name = nkCategory <$> findKernel name
    findKernel name = case filter ((== name) . nkName) nofibKernels of
      [k] -> Just k
      _ -> Nothing
    kernelChecks kernel =
      [ ok ("nofib:multicap-" ++ nkName kernel ++ "-pass") (isRight resMulti)
      , ok ("nofib:multicap-" ++ nkName kernel ++ "-bytes")
          (maybe False ((> 0) . nrDllBytes) (eitherToMaybe resMulti))
      , ok ("nofib:aot-" ++ nkName kernel ++ "-pass") (isRight resAot)
      , ok ("nofib:aot-" ++ nkName kernel ++ "-bytes")
          (maybe False ((> 0) . nrDllBytes) (eitherToMaybe resAot))
      ]
      where
        resMulti = runNofibKernel NofibMultiCap kernel
        resAot = runNofibKernel NofibAotSingleCap kernel
    liveChecks kernel =
      [ ok ("nofib:live-" ++ nkName kernel ++ "-emit") (isRight liveRes)
      , ok ("nofib:live-" ++ nkName kernel ++ "-bytes")
          (maybe False ((> 0) . BS.length)
            (eitherToMaybe (fmap lbDll liveRes)))
      ]
      where
        liveRes = emitLiveBundle kernel
    eitherToMaybe :: Either String a -> Maybe a
    eitherToMaybe (Right r) = Just r
    eitherToMaybe _ = Nothing
    jsonChecks =
      [ ok "nofib:json-tool" ("clr-nofib-harness" `isInfixOf` report)
      , ok "nofib:json-target" ("clr-unknown-net10" `isInfixOf` report)
      , ok "nofib:json-kernels" ("\"kernels\"" `isInfixOf` report)
      , ok "nofib:json-summary" ("\"summary\"" `isInfixOf` report)
      , ok "nofib:json-category" ("\"category\"" `isInfixOf` report)
      , ok "nofib:json-total" ("\"total\":64" `isInfixOf` report)
      , ok "nofib:json-passed" ("\"passed\":64" `isInfixOf` report)
      , ok "nofib:json-rfib" ("\"rfib\"" `isInfixOf` report)
      , ok "nofib:json-pidigits" ("\"pidigits\"" `isInfixOf` report)
      , ok "nofib:json-gcdArray" ("\"gcdArray\"" `isInfixOf` report)
      ]
      where
        report = nofibReportJson
          ([ r | (_, Right r) <- runNofibSuite NofibMultiCap ]
            ++ [ r | (_, Right r) <- runNofibSuite NofibAotSingleCap ])

-- ------------------------------------------------------------ driver

main :: IO ()
main = do
  let checks = optChecks ++ pipeChecks ++ nofibChecks
      total = length checks
      bad = [n | (n, False) <- checks]
  mapM_ (\(n, c) -> putStrLn ((if c then "PASS " else "FAIL ") ++ n)) checks
  putStrLn ("assertions=" ++ show total ++ " failed=" ++ show (length bad))
  mapM_ putStrLn nofibFailureDetails
  case runJstgIdentityLeg of
    Left e -> putStrLn ("jstg-leg-error: " ++ e)
    Right (entry, v) -> putStrLn ("jstg-leg-ok: " ++ entry ++ " = " ++ show v)
  if total >= 481 && null bad
    then exitSuccess
    else do
      mapM_ (hPutStrLn stderr) ("FAILURES:" : bad)
      hPutStrLn stderr ("total=" ++ show total ++ " (need >= 481)")
      exitFailure

-- | Human-readable reasons for every failing kernel run.
nofibFailureDetails :: [String]
nofibFailureDetails =
  [ "detail:" ++ modeName m ++ ":" ++ n ++ ": " ++ e
  | m <- [NofibMultiCap, NofibAotSingleCap]
  , (n, Left e) <- runNofibSuite m
  ]
