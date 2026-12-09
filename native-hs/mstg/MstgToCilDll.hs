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
  , regionMethod
  , mstgToDllWithRegions
  , mstgModulesToCilAssembly
  , mstgModulesToCilAssemblyEntry
  , mstgModulesToDll
  , mstgModulesToDllEntry
  , mstgModulesToDllWithEntry
  ) where

import Data.Word (Word32)
import qualified Data.ByteString as BS
import CilAst
  ( CilAssembly (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , Label (..)
  , sysObject
  )
import CilDllWriter
  ( EhRegion (..)
  , PeFlavor (..)
  , writeDll
  , writeDllAnyCpu
  , writeDllWithEh
  )
import CilSimOracle (OracleValue, evalMethod)
import GhcClrRtsGen (rtsTypeDefs)
import JstgToCil
  ( IlBody (..)
  , IlTryCatch (..)
  , checkIlTryCatch
  , lowerDocLenient
  , lowerDocWithEntry
  , lowerDocWithName
  , lowerDocsStrict
  , lowerDocsWithEntryStrict
  )
import qualified Jstg.Ast as Ast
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

-- ------------------------------------------------- Multi-module (w268-09)
--
-- Note [Multi-Module Joint Lowering in the Binary Bridge]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A multi-module program (@Lib -> Main@) cannot ride the
-- single-document path: each 'MstgModule' bridges to its own JSTG
-- document, and only the joint lowerer ('JstgToCil.lowerDocsStrict' \/
-- 'JstgToCil.lowerDocsWithEntryStrict') plans every binding in one
-- callee\/Pap namespace, so a cross-module reference dispatched from
-- @Main@ resolves to the callee's home code class instead of refusing
-- as an unknown external. The strict wrappers fail closed on any
-- per-binding refusal (no link stubs in a runnable image), on an empty
-- module list, and on duplicate modules (rejected by the joint
-- planner). The entry variant synthesizes the dedicated
-- @<assembly>.Entry@ type (see Note [Boot Assembly Entry] in
-- "JstgToCil"); 'CilDllWriter' then re-checks that its @Main@ has the
-- host-resolvable @void Main(string[])@ shape before emission. The
-- emitted image uses the AnyCPU envelope ('writeDllAnyCpu') so
-- CoreCLR executes it live on this host, and every emission is gated
-- by 'verifyBridgeDll' ('PeCliVerifier.verifyDll').

-- | Lower several MSTG modules jointly into one CIL assembly named
-- @asmName@ (see Note [Multi-Module Joint Lowering in the Binary
-- Bridge]). An empty module list refuses.
mstgModulesToCilAssembly :: String -> [MstgModule] -> Either String CilAssembly
mstgModulesToCilAssembly asmName mms = do
  docs <- mstgDocs mms
  lowerDocsStrict asmName docs

-- | Joint lowering with a runnable entry point: the named entry
-- binding (preferably the @:Main@ binder) becomes invokable through
-- the dedicated @Entry@ type's public static @Main(string[])@.
mstgModulesToCilAssemblyEntry
  :: String -> String -> [MstgModule] -> Either String CilAssembly
mstgModulesToCilAssemblyEntry entry asmName mms = do
  docs <- mstgDocs mms
  lowerDocsWithEntryStrict entry asmName docs

mstgDocs :: [MstgModule] -> Either String [Ast.AstDoc]
mstgDocs [] = Left "mstgModulesToCilAssembly: empty module list"
mstgDocs mms = mapM toJstgDoc mms

-- | Lower several MSTG modules jointly to a verified AnyCPU @.dll@.
mstgModulesToDll :: String -> [MstgModule] -> Either String BS.ByteString
mstgModulesToDll asmName mms = do
  asm <- mstgModulesToCilAssembly asmName mms
  dll <- writeDllAnyCpu asm
  case verifyBridgeDll dll of
    Left why -> Left ("mstgModulesToDll: emitted dll failed verification: " ++ why)
    Right _ -> Right dll

-- | Joint lowering to a verified AnyCPU @.dll@ with a runnable entry
-- point (see 'mstgModulesToCilAssemblyEntry').
mstgModulesToDllEntry
  :: String -> String -> [MstgModule] -> Either String BS.ByteString
mstgModulesToDllEntry entry asmName mms = do
  asm <- mstgModulesToCilAssemblyEntry entry asmName mms
  dll <- writeDllAnyCpu asm
  case verifyBridgeDll dll of
    Left why -> Left ("mstgModulesToDllEntry: emitted dll failed verification: " ++ why)
    Right _ -> Right dll

-- | Optimized joint variant: run the pass pipeline under the CLR
-- profile per module (lint boundaries as in 'mstgToDllWith'), then
-- lower jointly and emit the runnable @.dll@.
mstgModulesToDllWithEntry
  :: TargetProfile -> [MstgToDo] -> String -> String -> [MstgModule]
  -> Either String BS.ByteString
mstgModulesToDllWithEntry profile passes entry asmName mms = do
  optimized <- mapM (optOne profile passes) mms
  mstgModulesToDllEntry entry asmName optimized
  where
    optOne prof ps mm = case runMstgPipeline (defaultOptEnv prof) ps mm of
      Left errs -> Left ("mstgModulesToDllWithEntry: opt lint failed: "
        ++ unlines (map showLint (take 3 errs)))
      Right mod2 -> Right mod2
    showLint err = "[" ++ lintScope err ++ "] " ++ lintMessage err

-- ------------------------------------------------- EH regions (w265-09)
--
-- Note [Structured Regions in the Binary Bridge]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The cooperative @catch#@\/@raise#@ lowering keeps Haskell
-- exception state on the explicit fiber stack (INV-STACK-001..005);
-- the structured 'IlTryCatch' regions of w264-07 are the binary
-- spelling for fragments that genuinely throw CIL exceptions
-- ('ilRaiseInstrs', atomic fragments under a handler). This bridge
-- turns one top-level region into a static method whose labelled
-- body ends try and handler with @IBr@ to the region end -- the
-- writer encodes those as @leave@ and emits the clause (see Note
-- [Binary EH Clauses] in "CilDllWriter") -- after 'checkIlTryCatch'
-- proves the stack shape. Nested regions refuse closed here: the
-- text renderer nests freely, but one binary clause per method
-- keeps the label\/leave contract auditable. Fragment arguments
-- (@ILdArg@) become object parameters; volatile\/Interlocked
-- fragments lower unchanged, carrying their MemberRef\/MethodSpec
-- tokens into the emitted metadata.

-- | One structured region as a labelled method plus its
-- 'EhRegion' clause (see Note [Structured Regions in the Binary
-- Bridge]). The method name is @ehRegion<index>@.
regionMethod :: Int -> IlTryCatch -> Either String (CilMethod, EhRegion)
regionMethod idx region = do
  _ <- checkIlTryCatch region
  (tryInstrs, catchInstrs) <- case (iltcTry region, iltcCatch region) of
    (IlInstrs t, IlInstrs c) -> Right (t, c)
    _ -> Left ("mstgToDllWithRegions: nested IlTryCatch in region "
      ++ show idx ++ " unsupported for binary EH emission")
  let tryL = Label ("eh" ++ show idx ++ "$try")
      handlerL = Label ("eh" ++ show idx ++ "$handler")
      endL = Label ("eh" ++ show idx ++ "$end")
      nargs = regionArity (tryInstrs ++ catchInstrs)
      params = [("arg" ++ show i, TObject) | i <- [0 .. nargs - 1]]
      body = [ILabel tryL] ++ tryInstrs
        ++ [IBr endL, ILabel handlerL] ++ catchInstrs
        ++ [IBr endL, ILabel endL, INop, IRet]
  Right
    ( CilMethod ("ehRegion" ++ show idx) (iltcResult region) params
        True True False True [] Nothing body Nothing False
    , EhRegion tryL handlerL endL (iltcCatchType region) 0 )

-- | Highest argument index touched by a fragment (+1), through
-- prefix wrappers; 0 when the fragment touches no argument.
regionArity :: [CilInstr] -> Int
regionArity instrs = maximum (0 : [n + 1 | i <- instrs, Just n <- [argOf i]])
  where
    argOf :: CilInstr -> Maybe Int
    argOf instr = case instr of
      ILdArg n -> Just (fromIntegral n)
      ILdArgA n -> Just (fromIntegral n)
      IStArg n -> Just (fromIntegral n)
      IVolatile inner -> argOf inner
      ITail inner -> argOf inner
      _ -> Nothing

-- | Lower a module and emit a verified @.dll@ carrying binary EH
-- clauses for the given structured regions (see Note
-- [Structured Regions in the Binary Bridge]). Region methods live
-- in one appended @EhRegions@ type; RTS cell types referenced by
-- atomic fragments are merged in when absent. Any region or
-- region-shape refusal fails the whole emission closed.
mstgToDllWithRegions
  :: MstgModule -> [IlTryCatch] -> Either String BS.ByteString
mstgToDllWithRegions mm regions = do
  asm0 <- mstgToCilAssembly mm
  built <- mapM (uncurry regionMethod) (zip [0 ..] regions)
  let ns = bridgeAssemblyName mm
      methods = map fst built
      ehMap = [((ns, "EhRegions", metName m), [reg])
              | (m, reg) <- built]
      existing = [(tdNamespace td, tdName td) | td <- caTypes asm0]
      extraRts = [td | td <- rtsTypeDefs
                     , (tdNamespace td, tdName td) `notElem` existing]
      regType = CilTypeDef ns "EhRegions" True True False sysObject []
        methods
      asm = asm0 { caTypes = caTypes asm0 ++ extraRts ++ [regType] }
  dll <- writeDllWithEh Pe64 ehMap asm
  case verifyBridgeDll dll of
    Left why -> Left ("mstgToDllWithRegions: emitted dll failed verification: "
      ++ why)
    Right _ -> Right dll
