-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Live CoreCLR 10 console-exe emitter over 'CilDllWriter'.
--
-- 'emitRealKernel' turns a genuine 'RealKernel' into a runnable
-- framework-dependent console bundle: @\<app\>.dll@ (PE32+/CIL via
-- 'writeDll', entry point @Bench.Program.Main(string[])@) plus
-- @\<app\>.runtimeconfig.json@ (via 'writeRuntimeConfig', .NET 10).
--
-- The emitted program prints the kernel's exact oracle stdout lines,
-- then @---TIMING---@, then the accumulation of the 5 timed @Run()@
-- results, then 5 per-iteration nanosecond lines measured in-process
-- with @System.Diagnostics.Stopwatch.GetTimestamp@ \/
-- @Stopwatch.get_Frequency@ (5 untimed warmup iterations precede the
-- timed ones). The Tier-3 FFI kernel carries a real P\/Invoke
-- @DllImport(ffi_helper, bench_transform, cdecl)@ leaf, surfaced in
-- 'lbPInvoke'; every other kernel has 'lbPInvoke' 'Nothing'.
--
-- Pure Haskell, @base@ only, no 'IO'.
module ClrLiveExeEmitter
  ( LiveBundle (..)
  , emitRealKernel
  ) where

import qualified Data.ByteString as BS
import CilAst
  ( CilMethod (..)
  , CilPInvoke (..)
  , CilTypeDef (..)
  )
import CilDllWriter (writeDllAnyCpu, writeRuntimeConfig)
import ClrLiveKernelCommon (RealKernel (..))

-- | Emitted runnable bundle: the @.dll@ bytes, the
-- @.runtimeconfig.json@ text, the optional real P\/Invoke leaf, and
-- notes.
data LiveBundle = LiveBundle
  { lbApp :: String
  , lbDll :: BS.ByteString
  , lbRuntimeConfig :: String
  , lbPInvoke :: Maybe (String, String)
  , lbNotes :: [String]
  } deriving (Eq, Show)

-- | The real P\/Invoke leaf of a kernel, if any: @(library, entry)@.
kernelPInvoke :: RealKernel -> Maybe (String, String)
kernelPInvoke kernel =
  case [ (piModule pin, piEntry pin)
       | td <- rkProgram kernel : rkExtraTypes kernel
       , m <- tdMethods td
       , Just pin <- [metPInvoke m]
       ] of
    (leaf : _) -> Just leaf
    [] -> Nothing

-- | Emit the runnable bundle for a genuine kernel.
emitRealKernel :: RealKernel -> Either String LiveBundle
emitRealKernel kernel = do
  check (not (null (rkApp kernel))) "empty app name"
  dll <- case writeDllAnyCpu (rkAssembly kernel) of
    Left why -> Left ("ClrLiveExeEmitter: writeDllAnyCpu refused: " ++ why)
    Right bytes -> Right bytes
  let pin = kernelPInvoke kernel
  Right LiveBundle
    { lbApp = rkApp kernel
    , lbDll = dll
    , lbRuntimeConfig = writeRuntimeConfig (rkApp kernel)
    , lbPInvoke = pin
    , lbNotes =
        [ "entry=Bench.Program.Main(string[])->void"
        , "oracle=" ++ compactFirst (rkExpectedStdout kernel)
        , "output=System.Console.WriteLine(int64)"
        , "timing=System.Diagnostics.Stopwatch.GetTimestamp/get_Frequency"
        ]
        ++ case pin of
          Just (lib, entry) ->
            ["pinvoke=DllImport(" ++ lib ++ ", " ++ entry ++ ", cdecl)"]
          Nothing -> []
    }
  where
    check :: Bool -> String -> Either String ()
    check True _ = Right ()
    check False msg = Left ("ClrLiveExeEmitter: " ++ msg)
    -- | First oracle line for the notes (bench cells print a single
    -- int line; NoFib oracles may carry more lines).
    compactFirst :: String -> String
    compactFirst s = case lines s of
      (first : _) -> first
      [] -> ""
