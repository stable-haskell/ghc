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
--
-- Note [Tier11 B3 Emitter Preview]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Tier-11 slice fuses bundle preview emission behind the exact
-- legacy shapes (INV-QUAL-006: no benchmark-name special-casing
-- anywhere):
--
-- * 'bundleNotesTextB11': single-pass 'ShowS' rendering of the note
--   block (no @(++)@ chains, no intermediate line list); applying
--   it to the empty output is exactly @unlines@ over 'bundleNotesB9';
-- * 'emitPreviewB11': one construction computes the P\/Invoke leaf,
--   the note list, and the rendered note text together (callers
--   needing both no longer traverse the oracle stdout twice or
--   re-render the notes); 'emitRealKernel' is the bundle half of
--   the same construction with a byte-identical bundle.
module ClrLiveExeEmitter
  ( LiveBundle (..)
  , emitRealKernel
  , emitPreviewB11
  , bundleNotesTextB11
  , kernelPInvoke
  , kernelPInvokeB9
  , compactFirstB9
  , bundleNotesB9
  , bundleNotesTextB3
  , emitRealKernelB3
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

-- | Render the bundle note block with a single-pass 'ShowS'
-- builder (see Note [Tier11 B3 Emitter Preview]): applying the
-- builder to the empty output is exactly @unlines (bundleNotesB9
-- kernel pin)@.
bundleNotesTextB11 :: RealKernel -> Maybe (String, String) -> ShowS
bundleNotesTextB11 kernel pin =
  showString "entry=Bench.Program.Main(string[])->void\n"
  . showString "oracle=" . showString (compactFirstB9 (rkExpectedStdout kernel))
  . showString "\noutput=System.Console.WriteLine(int64)\n"
  . showString "timing=System.Diagnostics.Stopwatch.GetTimestamp/get_Frequency\n"
  . case pin of
      Just (lib, entry) ->
        showString "pinvoke=DllImport(" . showString lib
        . showString ", " . showString entry . showString ", cdecl)\n"
      Nothing -> id

-- | Emit the runnable bundle plus the pre-rendered note block in one
-- construction: the P\/Invoke leaf, the note list, and the note text
-- share a single leaf search and a single oracle-stdout pass
-- (see Note [Tier11 B3 Emitter Preview]).
emitPreviewB11 :: RealKernel -> Either String (LiveBundle, String)
emitPreviewB11 kernel = do
  check (not (null (rkApp kernel))) "empty app name"
  dll <- case writeDllAnyCpu (rkAssembly kernel) of
    Left why -> Left ("ClrLiveExeEmitter: writeDllAnyCpu refused: " ++ why)
    Right bytes -> Right bytes
  let pin = kernelPInvoke kernel
      notes = bundleNotesB9 kernel pin
  Right
    ( LiveBundle
        { lbApp = rkApp kernel
        , lbDll = dll
        , lbRuntimeConfig = writeRuntimeConfig (rkApp kernel)
        , lbPInvoke = pin
        , lbNotes = notes
        }
    , bundleNotesTextB11 kernel pin ""
    )
  where
    check :: Bool -> String -> Either String ()
    check True _ = Right ()
    check False msg = Left ("ClrLiveExeEmitter: " ++ msg)

-- | Emit the runnable bundle for a genuine kernel.
emitRealKernel :: RealKernel -> Either String LiveBundle
emitRealKernel kernel = fst <$> emitPreviewB11 kernel

-- ------------------------------------------------------------ B3 live driver
--
-- B3 entries over the Tier-9\/Tier-11 linear cores behind the exact
-- legacy shapes (see Note [B3 CLR Live Driver Perf] in 'JstgToCil';
-- INV-QUAL-006: no benchmark-name special-casing anywhere in this
-- section).

-- | Render the bundle note block as a plain string (see Note [B3 CLR
-- Live Driver Perf] in 'JstgToCil'): applying the Tier-11
-- single-pass 'ShowS' builder to the empty output, exactly @unlines
-- (bundleNotesB9 kernel pin)@ with no @(++)@ chain and no
-- intermediate line list.
bundleNotesTextB3 :: RealKernel -> Maybe (String, String) -> String
bundleNotesTextB3 kernel pin = bundleNotesTextB11 kernel pin ""

-- | Emit the runnable bundle plus the pre-rendered note block
-- through the fused single construction (see Note [B3 CLR Live
-- Driver Perf] in 'JstgToCil'): exactly 'emitPreviewB11', so the
-- P\/Invoke leaf search and the oracle-stdout pass run once for both
-- halves.
emitRealKernelB3 :: RealKernel -> Either String (LiveBundle, String)
emitRealKernelB3 = emitPreviewB11
