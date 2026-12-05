-- SPDX-License-Identifier: Apache-2.0
-- | @MSTG 3.0@ to CLR codegen bridge: direct @MstgModule -> PE32+\/CIL@.
--
-- Optimized ('clr10Profile') 'MstgModule' programs lower through
-- 'toJstgDoc' (every managed node -- 'MPureRecCall', 'MUnboxedReturn',
-- 'MSingleEntry', 'MSelector', 'MRegionVirtualCon', 'MTmcLoop',
-- 'PublishConRef'\/'PublishSharedRelease' barriers, 'MChargeBytes' --
-- returns to valid base-subset JSTG) into the existing Day-1\/Day-2
-- 'JstgToCil' lowerer, then to a verified @.dll@ via 'CilDllWriter'.
-- Any pass count (@0@, @1@, or all @6@ 'MstgOpt' passes) is admitted;
-- the bridge refuses loudly when lowering or verification fails.
--
-- Note [B3 PkgCas Slices Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 audit: this bridge is already @O(N)@: assembly naming is
-- a single 'map' pass over the module name and lowering delegates to
-- the linearized 'MstgBridge.toJstgDoc' path with no repeated
-- lookups, '(++)' accumulation, or per-key concatenation. No
-- behavior change; the Note records the audit.
module MstgToCilDll
  ( mstgToCilAssembly
  , mstgToCilAssemblyLenient
  , mstgToCilAssemblyEntry
  , mstgToDll
  , mstgToDllEntry
  , mstgToDllWith
  , verifyBridgeDll
  , verifyBridgeDllSummary
  , maxStackBridgeDll
  , evalBridgeMethod
  , bridgeAssemblyName
  ) where

import Data.Word (Word32)
import qualified Data.ByteString as BS
import CilAst (CilAssembly (..))
import CilDllWriter (writeDll, writeDllAnyCpu)
import CilSimOracle (OracleValue, evalMethod)
import JstgToCil (lowerDocLenient, lowerDocWithEntry, lowerDocWithName)
import MstgAst
import MstgBridge (toJstgDoc)
import MstgLint (LintError (..))
import MstgOpt
import PeCliVerifier (DllSummary (..), listMethods, maxStackVerify, verifyDll)

-- | Assembly name for a bridged module: the MSTG module name with
-- non-identifier characters mapped to underscores.
bridgeAssemblyName :: MstgModule -> String
bridgeAssemblyName mm = map dotToUnderscore (mstgName mm)
  where
    dotToUnderscore '.' = '_'
    dotToUnderscore c = c

-- | Lower an 'MstgModule' to a CIL assembly through base-subset JSTG.
-- Managed optimization nodes must already have been lowered by
-- 'toJstgDoc'; anything the Day-1\/Day-2 lowerer cannot represent is
-- refused with the lowerer's reason.
mstgToCilAssembly :: MstgModule -> Either String CilAssembly
mstgToCilAssembly mm = do
  doc <- toJstgDoc mm
  lowerDocWithName (bridgeAssemblyName mm) doc

-- | Lenient variant: refused bindings become 'refusalClass' stubs and
-- are reported alongside the assembly. Fails when nothing lowerable
-- remains.
mstgToCilAssemblyLenient :: MstgModule -> Either String (CilAssembly, [(String, String)])
mstgToCilAssemblyLenient mm = do
  doc <- toJstgDoc mm
  lowerDocLenient doc

-- | Lower an 'MstgModule' directly to verified PE32+\/CIL @.dll@ bytes:
-- JSTG lowering, deterministic DLL emission, then 'verifyDll'.
mstgToDll :: MstgModule -> Either String BS.ByteString
mstgToDll mm = do
  asm <- mstgToCilAssembly mm
  dll <- writeDll asm
  case verifyBridgeDll dll of
    Left why -> Left ("mstgToDll: emitted dll failed verification: " ++ why)
    Right _ -> Right dll

-- | Lower an 'MstgModule' to a CIL assembly with a runnable entry
-- point (see 'JstgToCil.lowerDocWithEntry'): the named entry closure
-- becomes invokable through a public static @Main(string[])@. Used
-- for canonical programs; every other caller keeps the entry-less
-- assembly.
mstgToCilAssemblyEntry :: String -> MstgModule -> Either String CilAssembly
mstgToCilAssemblyEntry entry mm = do
  doc <- toJstgDoc mm
  lowerDocWithEntry entry (bridgeAssemblyName mm) doc

-- | Lower an 'MstgModule' directly to verified AnyCPU PE32\/CIL
-- @.dll@ bytes with a runnable entry point (see
-- 'mstgToCilAssemblyEntry'). Unlike 'mstgToDll' (PE32+, kept for its
-- existing golden-pinned consumers), the canonical live-exec image
-- uses 'writeDllAnyCpu': CoreCLR's native binder rejects PE64
-- images on ARM64 hosts, so only the AnyCPU envelope executes live
-- (see 'CilDllWriter.writeDllAnyCpu').
mstgToDllEntry :: String -> MstgModule -> Either String BS.ByteString
mstgToDllEntry entry mm = do
  asm <- mstgToCilAssemblyEntry entry mm
  dll <- writeDllAnyCpu asm
  case verifyBridgeDll dll of
    Left why -> Left ("mstgToDllEntry: emitted dll failed verification: " ++ why)
    Right _ -> Right dll

-- | Optimized variant: run the given pass pipeline under the CLR
-- profile with lint boundaries, then emit the @.dll@. Used for @-O0@
-- (@[]@), single-pass, and full 6-pass (@defaultPipeline@) emission;
-- cross-pass semantic equality is the caller's oracle check.
mstgToDllWith :: TargetProfile -> [MstgToDo] -> MstgModule -> Either String BS.ByteString
mstgToDllWith profile passes mm = do
  let env = defaultOptEnv profile
  optimized <- case runMstgPipeline env passes mm of
    Left errs -> Left ("mstgToDllWith: opt lint failed: " ++ unlines (map showLint (take 3 errs)))
    Right mod2 -> Right mod2
  mstgToDll optimized
  where
    showLint err = "[" ++ lintScope err ++ "] " ++ lintMessage err

-- | Verify bridged @.dll@ bytes (pure-Haskell PE\/CLI verifier) and
-- report the @(name, token)@ method table.
verifyBridgeDll :: BS.ByteString -> Either String [(String, Word32)]
verifyBridgeDll dll = do
  summary <- verifyDll dll
  Right (listMethods summary)

-- | Verifier summary for bridged @.dll@ bytes.
verifyBridgeDllSummary :: BS.ByteString -> Either String DllSummary
verifyBridgeDllSummary = verifyDll

-- | Per-method exact @maxstack@ verification for bridged @.dll@ bytes.
maxStackBridgeDll :: BS.ByteString -> Either String [(Word32, Int, Int)]
maxStackBridgeDll = maxStackVerify

-- | Execute one bridged kernel method on the object-heap CIL oracle.
evalBridgeMethod :: BS.ByteString -> String -> [Integer] -> Either String OracleValue
evalBridgeMethod = evalMethod
