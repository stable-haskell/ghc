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
--
-- Note [Tier9 B3 Emitter Builders]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Tier-9 slice linearizes bundle emission behind the exact legacy
-- shapes (INV-QUAL-006: no benchmark-name special-casing anywhere):
--
-- * 'kernelPInvokeB9': first-hit single-pass search over
--   @rkProgram : rkExtraTypes@ (the legacy comprehension built the
--   full leaf list for every type and method, then selected its
--   first element);
-- * 'compactFirstB9': 'takeWhile' to the first newline (the legacy
--   'lines' split allocated every oracle line to keep just the first);
-- * 'bundleNotesB9': cons-chain note assembly (no singleton-list
--   appends).
-- 'kernelPInvoke' and 'emitRealKernel' delegate to the B9 cores, so
-- every existing caller observes byte-identical bundles.
module ClrLiveExeEmitter
  ( LiveBundle (..)
  , emitRealKernel
  , kernelPInvoke
  , kernelPInvokeB9
  , compactFirstB9
  , bundleNotesB9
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
-- (see Note [Tier9 B3 Emitter Builders]).
kernelPInvoke :: RealKernel -> Maybe (String, String)
kernelPInvoke = kernelPInvokeB9

-- | First-hit P\/Invoke leaf search: methods are visited in program
-- order (@rkProgram@ first, then @rkExtraTypes@) and the first leaf
-- wins, exactly as selecting the first element of the legacy
-- full list did, but without building the intermediate leaf list.
-- (see Note [Tier9 B3 Emitter Builders]).
kernelPInvokeB9 :: RealKernel -> Maybe (String, String)
kernelPInvokeB9 kernel = go (rkProgram kernel : rkExtraTypes kernel)
  where
    go :: [CilTypeDef] -> Maybe (String, String)
    go [] = Nothing
    go (td : tds) = case firstPin (tdMethods td) of
      Just leaf -> Just leaf
      Nothing -> go tds
    firstPin :: [CilMethod] -> Maybe (String, String)
    firstPin [] = Nothing
    firstPin (m : ms) = case metPInvoke m of
      Just pin -> Just (piModule pin, piEntry pin)
      Nothing -> firstPin ms

-- | First oracle line for the notes (bench cells print a single
-- int line; NoFib oracles may carry more lines): the strict prefix
-- before the first newline, which is exactly the first element of
-- @lines@ output ('lines' splits on @\\n@ only; the empty input
-- contributes no first line).
-- (see Note [Tier9 B3 Emitter Builders]).
compactFirstB9 :: String -> String
compactFirstB9 = takeWhile (/= '\n')

-- | Bundle note assembly behind a cons chain (no singleton appends).
-- (see Note [Tier9 B3 Emitter Builders]).
bundleNotesB9 :: RealKernel -> Maybe (String, String) -> [String]
bundleNotesB9 kernel pin =
  "entry=Bench.Program.Main(string[])->void"
  : ("oracle=" ++ compactFirstB9 (rkExpectedStdout kernel))
  : "output=System.Console.WriteLine(int64)"
  : "timing=System.Diagnostics.Stopwatch.GetTimestamp/get_Frequency"
  : case pin of
      Just (lib, entry) ->
        ["pinvoke=DllImport(" ++ lib ++ ", " ++ entry ++ ", cdecl)"]
      Nothing -> []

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
    , lbNotes = bundleNotesB9 kernel pin
    }
  where
    check :: Bool -> String -> Either String ()
    check True _ = Right ()
    check False msg = Left ("ClrLiveExeEmitter: " ++ msg)
