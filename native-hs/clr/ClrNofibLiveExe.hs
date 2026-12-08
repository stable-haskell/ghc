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
  , buildConstsB3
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
import qualified Data.List (foldl')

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

-- Note [B3 Native Clr Rem Perf]
-- Single-pass O(N) bundle assembly for the rem-b3 slice.
--
-- The hot paths in this slice move from quadratic @(++)@ chains,
-- repeated 'length' traversals, and repeated linear scans to strict
-- single-pass builders with byte-identical results:
--
-- * Difference-list splices ('appendB3', 'spawnInstrsB3',
--   'concFieldsB3', 'concFields3B3', 'tagB3' in the Tier live-kernel
--   modules) are applied exactly once, so every chunk is copied
--   exactly once instead of once per preceding @(++)@. Instruction
--   evaluation order is unchanged, hence every emitted CIL method
--   body, field table, label, and oracle stdout is byte-identical.
-- * 'buildConstsB3' below walks the method parameters and the harness
--   arguments in lockstep in ONE pass with a reverse-cons accumulator:
--   no 'length' calls and no intermediate @zip@/@map@ lists on the
--   success path. The two 'length' calls survive ONLY on the arity
--   mismatch path, and the refusal string is rendered with the same
--   'ShowS' pieces in the same order, so the 'Left' value is
--   byte-identical to the legacy message.
-- * 'nofibKernelIndexB3' ('ClrLiveNofibKernels') and
--   'programNameSetB3' ('ClrLiveNofibCorpus') are built once with a
--   strict 'foldl'' ('Set'\/'Map' insertion), turning repeated linear
--   name scans into @O(log N)@ probes. They intentionally do NOT
--   replace the exact-unique seekers ('findEntryB3' here,
--   'lookupProgramB3' in the corpus): duplicate names collapse in a
--   'Map'\/'Set', while the seekers fail closed with 'Nothing'\/'Left'
--   on duplicates. Both shapes coexist; the check binary pins their
--   agreement on the duplicate-free campaign lists.
--
-- INV-QUAL-006: no new flags, no benchmark-name special-casing, no
-- weakened refusals anywhere in this slice.
--
-- | Runnable console assembly for a kernel: the kernel's own types
-- plus a @Main(string[])@ entry that prints the kernel result.
liveAsmFor :: NofibKernel -> Either String CilAssembly
liveAsmFor kernel = do
  td <- nofibKernelClass kernel
  meth <- findEntryB3 (tdMethods td) (nkName kernel)
  let params = metParams meth
      ret = metReturn meth
  consts <- buildConstsB3 params (nkArgs kernel) (nkName kernel)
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
                (appendB3 [consts, [ICall kernelSite, ICall writeSite, IRet]])
                Nothing False
            ]
        }
  Right CilAssembly
    { caName = liveAppName kernel
    , caVersion = version0000
    , caTypes = snocB3 (caTypes (nkAsm kernel)) progClass
    , caEntryPoint = Just (CilEntryPoint "Nofib" "Program" "Main")
    }

-- | Single-pass snoc: one traversal, no @(++)@ re-copy.
-- See Note [B3 Native Clr Rem Perf].
snocB3 :: [a] -> a -> [a]
snocB3 xs y = foldr (:) [y] xs

-- | Single-pass splice of chunk lists: the difference-list
-- composition is applied once, so every chunk is copied exactly once
-- instead of once per preceding @(++)@.
-- See Note [B3 Native Clr Rem Perf].
appendB3 :: [[a]] -> [a]
appendB3 chunks = Data.List.foldl' (\d xs -> d . (xs ++)) id chunks []

-- | Single-pass strict argument build: walk the declared parameter
-- types and the harness argument words in lockstep, accumulating
-- constant-load instructions in reverse and flipping once. Exactly
-- one pass, no 'length', no intermediate zipped list. Arity mismatch
-- (either side exhausted first) fails closed with the legacy message.
-- See Note [B3 Native Clr Rem Perf].
buildConstsB3 :: [(String, CilType)] -> [Integer] -> String -> Either String [CilInstr]
buildConstsB3 params args name = go params args []
  where
    go :: [(String, CilType)] -> [Integer] -> [CilInstr] -> Either String [CilInstr]
    go [] [] acc = Right (reverse acc)
    go ((_, t) : ps) (k : ks) acc = case argConst t k of
      Left err -> Left err
      Right c -> let acc' = c : acc in acc' `seq` go ps ks acc'
    go ps ks _ = Left (renderArityB3 name ps ks)
    renderArityB3 :: String -> [(String, CilType)] -> [Integer] -> String
    renderArityB3 n ps ks =
      ( showString "ClrNofibLiveExe: argument count for "
        . showString n
        . showString ": assembly takes "
        . shows (length ps)
        . showString " but harness supplies "
        . shows (length ks)
      ) ""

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
