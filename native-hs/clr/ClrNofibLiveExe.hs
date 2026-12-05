-- SPDX-License-Identifier: Apache-2.0
-- | Runnable console-exe wrapper for the 'ClrNofibHarness' kernels.
--
-- 'liveAsmFor' reuses a kernel's own verified CIL assembly verbatim
-- (all of its types, including helpers like the binary-tree @Node@)
-- and appends a @Nofib.Program@ type whose @Main(string[])@ entry
-- pushes the kernel's constant arguments, calls the kernel method,
-- and prints the result with @System.Console.WriteLine@. The entry
-- overload is resolved from the kernel method's own return type
-- (@int32@ vs @int64@), so no per-kernel metadata is needed.
--
-- 'emitLiveBundle' serializes the wrapper with
-- 'CilDllWriter.writeDllAnyCpu', verifies it with
-- 'PeCliVerifier.verifyDll', and pairs it with the .NET 10
-- @.runtimeconfig.json@ plus the kernel's standalone native oracle
-- source and expected stdout. A live campaign then compiles
-- @nativeSrc@ with native @ghc@, runs @dotnet <app>.dll@, and diffs
-- both outputs byte-for-byte against @expectedStdout@.
--
-- Pure Haskell, no IO: file emission lives in 'ClrNofibLiveMain'.
module ClrNofibLiveExe
  ( LiveBundle (..)
  , liveAppName
  , liveAsmFor
  , findEntryB3
  , emitLiveBundle
  ) where

import qualified Data.ByteString as BS
import CilAst
  ( CallSite (..)
  , CilAssembly (..)
  , CilEntryPoint (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , rtConsole
  , version0000
  )
import CilDllWriter (writeDllAnyCpu, writeRuntimeConfig)
import ClrNofibHarness
  ( NofibKernel (..)
  , nofibKernelClass
  )
import PeCliVerifier (verifyDll)

-- | One runnable kernel bundle: console DLL bytes, the .NET 10
-- runtime config, the standalone native oracle source, and the
-- exact expected console stdout.
data LiveBundle = LiveBundle
  { lbApp :: String
  , lbDll :: BS.ByteString
  , lbRuntimeConfig :: String
  , lbNativeSrc :: String
  , lbExpectedStdout :: String
  } deriving (Eq, Show)

-- | Console application name for a kernel.
liveAppName :: NofibKernel -> String
liveAppName kernel = "nofib-live-" ++ nkName kernel

-- | @System.Console.WriteLine@ overload for a result type.
writeSiteFor :: CilType -> Either String CallSite
writeSiteFor TInt32 =
  Right (CallSite rtConsole "WriteLine" False [] TVoid [TInt32])
writeSiteFor TInt64 =
  Right (CallSite rtConsole "WriteLine" False [] TVoid [TInt64])
writeSiteFor other =
  Left ("ClrNofibLiveExe: no WriteLine overload for " ++ show other)

-- | Constant-load instruction for one kernel argument.
argConst :: CilType -> Integer -> Either String CilInstr
argConst TInt32 k = Right (ILdcI4 (fromIntegral k))
argConst TInt64 k = Right (ILdcI8 (fromInteger k))
argConst other _ =
  Left ("ClrNofibLiveExe: constant argument of type " ++ show other)

-- | Runnable console assembly for a kernel: the kernel's own types
-- plus a @Main(string[])@ entry that prints the kernel result.
liveAsmFor :: NofibKernel -> Either String CilAssembly
liveAsmFor kernel = do
  td <- nofibKernelClass kernel
  meth <- findEntryB3 (tdMethods td) (nkName kernel)
  let params = metParams meth
      ret = metReturn meth
  whenEq (length params) (length (nkArgs kernel))
    ("argument count for " ++ nkName kernel)
  consts <- mapM (uncurry argConst) (zip (map snd params) (nkArgs kernel))
  writeSite <- writeSiteFor ret
  let classRef = CilTypeRef Nothing (tdNamespace td) (tdName td)
      kernelSite = CallSite classRef (nkName kernel) False [] ret (map snd params)
      progClass = CilTypeDef
        { tdNamespace = "Nofib"
        , tdName = "Program"
        , tdPublic = True
        , tdSealed = True
        , tdAbstract = False
        , tdExtends = CilTypeRef (Just "mscorlib") "System" "Object"
        , tdFields = []
        , tdMethods =
            [ CilMethod "Main" TVoid [("args", TSzArray TString)]
                True True False True [] Nothing
                (consts ++ [ICall kernelSite, ICall writeSite, IRet])
                Nothing False
            ]
        }
  Right CilAssembly
    { caName = liveAppName kernel
    , caVersion = version0000
    , caTypes = caTypes (nkAsm kernel) ++ [progClass]
    , caEntryPoint = Just (CilEntryPoint "Nofib" "Program" "Main")
    }
  where
    whenEq :: Int -> Int -> String -> Either String ()
    whenEq a b what
      | a == b = Right ()
      | otherwise = Left ("ClrNofibLiveExe: " ++ what
          ++ ": assembly takes " ++ show a
          ++ " but harness supplies " ++ show b)

-- | Single-pass exact-unique method seek: one walk carries the
-- first matching method and fails closed on a second hit,
-- replacing the legacy @filter@-then-match build that retained the
-- whole candidate list
-- (see Note [B3 CLR Runner Perf] in 'ClrLiveRunner').
findEntryB3 :: [CilMethod] -> String -> Either String CilMethod
findEntryB3 methods want = seek methods Nothing
  where
    msg :: String
    msg = "ClrNofibLiveExe: no unique entry method " ++ want
    seek :: [CilMethod] -> Maybe CilMethod -> Either String CilMethod
    seek [] (Just m) = Right m
    seek [] Nothing = Left msg
    seek (m : rest) acc
      | metName m == want = case acc of
          Just _ -> Left msg
          Nothing -> seek rest (Just m)
      | otherwise = seek rest acc

-- | Serialize and verify one runnable bundle.
emitLiveBundle :: NofibKernel -> Either String LiveBundle
emitLiveBundle kernel = do
  asm <- liveAsmFor kernel
  dll <- writeDllAnyCpu asm
  _ <- verifyDll dll
  Right LiveBundle
    { lbApp = liveAppName kernel
    , lbDll = dll
    , lbRuntimeConfig = writeRuntimeConfig (liveAppName kernel)
    , lbNativeSrc = nkNativeSrc kernel
    , lbExpectedStdout = nkStdout kernel
    }
