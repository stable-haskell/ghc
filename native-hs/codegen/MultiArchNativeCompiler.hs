-- SPDX-License-Identifier: Apache-2.0
-- | Unified 6-target direct native cross-compiler.
--
-- 'compileTargetImage' lowers one 'MstgModule' for one 'MultiTarget'
-- through the content-addressed store ('compileWithCasMulti'), links the
-- reachable atoms, emits the finished image (Mach-O @MH_EXECUTE@, ELF64
-- PIE, or PE32+), and verifies the image structurally before returning
-- it. No external @clang@\/@as@\/@ld@\/@python@ is invoked on any path.
module MultiArchNativeCompiler
  ( TargetImage (..)
  , compileTargetImage
  , wordCmpPrimOpsM
  , primOpSupportedOn
  , modulePrimOps
  , preflightModule
  ) where

import qualified Data.ByteString as B
import CodeAtom (CodeAtom (..), linkReachable)
import ElfVerifier (verifyElfWithGot)
import ElfWriter (ElfKind (..), ElfMachine (..), emitElfWithGot)
import GotImageSection (ghcColdTableSymbol, ghcEntryGotSymbol)
import MachOVerifier (verifyMachOWithGot)
import MachOWriter (emitMachOWithGot)
import MstgAst
  ( MstgAlt (..)
  , MstgBind (..)
  , MstgExpr (..)
  , MstgItem (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRhs (..)
  )
import MstgToArm64Atoms (CompiledNative (..))
import qualified MstgToArm64Atoms as Arm64Atoms
import qualified MstgToX86_64Atoms as X86Atoms
import MstgToRv64Atoms (CompiledRv64 (..), rv64LinkReachable)
import MstgToX86_64Atoms (CompiledX86 (..), x86LinkReachable)
import MultiArchCasStore (CasStats, CompiledMulti (..), compileWithCasMulti)
import MultiArchTarget
import PeCoffVerifier (verifyPeWithGot)
import PeCoffWriter (PeArch (..), PeKind (..), emitPeWithGot)
import Rv64ElfEmit (emitRv64Elf)
import Rv64ElfVerifier (verifyRv64ElfPie)
import X86_64ImageEmit (emitX86Elf, emitX86Pe)

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): the @win-arm64@
-- loader-private filter below tested every atom export against a
-- two-element list through a per-export closure. 'isLoaderPrivateB3'
-- is the same test as direct O(1) equality with identical filtering:
-- atoms exporting @__ghc_entry_got@ or @__ghc_info_table@ are dropped,
-- everything else is kept in order.
-- See Note [B3 Codegen Atoms Perf].

-- | True for the loader-private symbols the @win-arm64@ image drops.
-- See Note [B3 Codegen Atoms Perf].
isLoaderPrivateB3 :: String -> Bool
isLoaderPrivateB3 e = e == ghcEntryGotSymbol || e == ghcColdTableSymbol

-- | One compiled, emitted, and verified image.
data TargetImage = TargetImage
  { tiTarget :: MultiTarget
  , tiBytes :: B.ByteString
  , tiStats :: CasStats
  , tiEntry :: String
  , tiGotSyms :: [String]
  }
  deriving (Eq, Show)

-- | Compile, emit, and verify one image for one target.
compileTargetImage
  :: MultiTarget
  -> BackendPassEpoch
  -> FilePath
  -> Bool
  -> String
  -> MstgModule
  -> IO (Either String TargetImage)
compileTargetImage tgt eps casDir doOpt entry mm
  | null entry = return (Left "refuse-multiarch: empty entry symbol")
  | otherwise = case preflightModule tgt mm of
      Left err -> return (Left err)
      Right () -> compileTargetImageGo tgt eps casDir doOpt entry mm

compileTargetImageGo
  :: MultiTarget
  -> BackendPassEpoch
  -> FilePath
  -> Bool
  -> String
  -> MstgModule
  -> IO (Either String TargetImage)
compileTargetImageGo tgt eps casDir doOpt entry mm = do
  result <- compileWithCasMulti tgt eps casDir doOpt entry mm
  case result of
    Left err -> return (Left err)
    Right (cm, stats) -> case cm of
      CMArm64 cn -> arm64Image tgt cn stats
      CMX86 cx -> x86Image tgt cx stats
      CMRv64 cx -> rv64Image tgt cx stats

-- Note [Unsigned Word comparison parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The unsigned @Word@\/@Word64@ comparison primops are lowered by the
-- AArch64 ('Arm64Atoms.wordCmpPrimOps') and x86-64
-- ('X86Atoms.wordCmpPrimOps') lanes but not by the RISC-V lane, so a
-- module using one must fail closed on @linux-riscv64@ before any CAS
-- work instead of deep inside that lane's primop refusal. 'wordCmpPrimOpsM'
-- is the shared list; 'preflightModule' also verifies the two lanes'
-- lists still agree, so a future one-lane addition cannot silently
-- drift the single-binary parity surface.
-- See Note [Unsigned Word comparisons] in "Arm64MstgCodegen".

-- | Unsigned comparison primops shared by the AArch64 and x86-64 lanes.
wordCmpPrimOpsM :: [String]
wordCmpPrimOpsM = Arm64Atoms.wordCmpPrimOps

-- | True when the target's family lowers @op@. Only the unsigned Word
-- comparison lane is classified here (supported on AArch64 and x86-64,
-- refused on RISC-V); every other primop is deferred to the atoms
-- lane, which refuses it there if unsupported.
primOpSupportedOn :: MultiTarget -> String -> Bool
primOpSupportedOn tgt op
  | op `elem` wordCmpPrimOpsM = targetFamily tgt /= FamRv64
  | otherwise = True

-- | All @MPrimOp@ names occurring in a module, in traversal order.
modulePrimOps :: MstgModule -> [String]
modulePrimOps mm = concatMap itemPrimOps (mstgItems mm)
  where
    itemPrimOps (MBindGroup _ binds) = concatMap bindPrimOps binds
    itemPrimOps (MStringItem _ _) = []
    bindPrimOps (MstgBind _ rhs) = rhsPrimOps rhs
    rhsPrimOps MClosure {rhsBody = e} = exprPrimOps e
    rhsPrimOps (MConRhs _ _ _ _) = []
    rhsPrimOps (MThunk e) = exprPrimOps e
    rhsPrimOps (MSingleEntry e) = exprPrimOps e
    rhsPrimOps (MSelector _ _ _) = []
    exprPrimOps (MOp (MPrimOp n) _ _ _) = [n]
    exprPrimOps (MOp _ _ _ _) = []
    exprPrimOps (MCase s _ _ alts) =
      exprPrimOps s ++ concatMap (\(MstgAlt _ _ body) -> exprPrimOps body) alts
    exprPrimOps (MLet _ binds body) =
      concatMap bindPrimOps binds ++ exprPrimOps body
    exprPrimOps (MLetNoEscape _ binds body) =
      concatMap bindPrimOps binds ++ exprPrimOps body
    exprPrimOps (MTick _ e) = exprPrimOps e
    exprPrimOps (MSpeculativeEval _ a b_) = exprPrimOps a ++ exprPrimOps b_
    exprPrimOps (MTmcLoop _ _ e _ _ _) = exprPrimOps e
    exprPrimOps (MSimdCountedLoop _ _ _ e) = exprPrimOps e
    exprPrimOps (MChargeBytes _ e) = exprPrimOps e
    exprPrimOps (MApp _ _) = []
    exprPrimOps (MVar _) = []
    exprPrimOps (MLit _) = []
    exprPrimOps (MCon _ _) = []
    exprPrimOps (MDirectCall _ _ _) = []
    exprPrimOps (MPureRecCall _ _ _ _) = []
    exprPrimOps (MUnboxedReturn _ _) = []
    exprPrimOps (MAllocCon _ _ _) = []
    exprPrimOps (MAllocSelector _ _ _) = []
    exprPrimOps (MRegionVirtualCon _ _) = []
    exprPrimOps (MManagedSlice _ _ _) = []
    exprPrimOps (MMakeHaskellWeak _ _ _) = []

-- | Fail-closed preflight: lane word-compare lists must agree, and
-- every primop in the module must be supported on this target.
-- See Note [Unsigned Word comparison parity].
preflightModule :: MultiTarget -> MstgModule -> Either String ()
preflightModule tgt mm
  | Arm64Atoms.wordCmpPrimOps /= X86Atoms.wordCmpPrimOps =
      Left "refuse-multiarch: AArch64/x86-64 wordCmpPrimOps parity drift"
  | otherwise = case filter (not . primOpSupportedOn tgt) (modulePrimOps mm) of
      [] -> Right ()
      (op : _) ->
        Left ("refuse-multiarch: primop " ++ op ++ " unsupported on " ++ targetName tgt)

-- | Link, emit, and verify an Arm64 unit for a Mach-O\/ELF\/PE target.
arm64Image :: MultiTarget -> CompiledNative -> CasStats -> IO (Either String TargetImage)
arm64Image tgt cn stats = case targetFamily tgt of
  FamArm64 ->
    let arch = targetCodeArch tgt
     in case linkReachable arch (cnStore cn) (cnEntry cn) of
          Left err -> return (Left err)
          Right reach -> case emitArm64 tgt reach cn of
            Left err -> return (Left err)
            Right img -> case verifyArm64 tgt img of
              Left err -> return (Left err)
              Right _ -> return (Right (TargetImage tgt img stats (cnEntry cn) (cnGotSyms cn)))
  _ -> return (Left "multiarch: arm64 unit for non-arm64 target")

-- | Emit an Arm64 image for a Mach-O\/ELF\/PE target. @win-arm64@ drops
-- the loader-private @__ghc_entry_got@\/@__ghc_info_table@ atoms, mirroring
-- the single-ISA @win-arm64@ proof (emission plus loader verification).
emitArm64 :: MultiTarget -> [CodeAtom] -> CompiledNative -> Either String B.ByteString
emitArm64 TgtDarwinArm64 reach cn =
  emitMachOWithGot reach (cnEntry cn) "app" (cnColdBytes cn) (cnGotSyms cn)
emitArm64 TgtLinuxArm64 reach cn =
  emitElfWithGot ElfPie ElfAarch64 reach (cnEntry cn) (cnColdBytes cn) (cnGotSyms cn)
emitArm64 TgtWinArm64 reach cn =
  emitPeWithGot PeArm64 PeExe reachPE (cnEntry cn) [] (cnColdBytes cn) (cnGotSyms cn)
  where
    -- See Note [B3 Codegen Atoms Perf].
    reachPE = filter (not . any isLoaderPrivateB3 . atomExports) reach
emitArm64 _ _ _ = Left "multiarch: arm64 emission for non-arm64 target"

-- | Structural verification before anything is written.
verifyArm64 :: MultiTarget -> B.ByteString -> Either String ()
verifyArm64 TgtDarwinArm64 img = case verifyMachOWithGot img of
  Left err -> Left err
  Right _ -> Right ()
verifyArm64 TgtLinuxArm64 img = case verifyElfWithGot ElfPie ElfAarch64 img of
  Left err -> Left err
  Right _ -> Right ()
verifyArm64 TgtWinArm64 img = case verifyPeWithGot PeArm64 PeExe img of
  Left err -> Left err
  Right _ -> Right ()
verifyArm64 _ _ = Left "multiarch: arm64 verification for non-arm64 target"

-- | Link, emit, and verify an x86-64 unit for an ELF\/PE target.
x86Image :: MultiTarget -> CompiledX86 -> CasStats -> IO (Either String TargetImage)
x86Image tgt cx stats = case targetFamily tgt of
  FamX86_64 -> case x86LinkReachable cx of
    Left err -> return (Left err)
    Right _ -> case emitX86 tgt cx of
      Left err -> return (Left err)
      Right img -> case verifyX86 tgt img of
        Left err -> return (Left err)
        Right _ -> return (Right (TargetImage tgt img stats (cxEntry cx) (cxGotSyms cx)))
  _ -> return (Left "multiarch: x86 unit for non-x86 target")

emitX86 :: MultiTarget -> CompiledX86 -> Either String B.ByteString
emitX86 TgtLinuxX86_64 = emitX86Elf
emitX86 TgtWinAmd64 = emitX86Pe
emitX86 _ = const (Left "multiarch: x86 emission for non-x86 target")

verifyX86 :: MultiTarget -> B.ByteString -> Either String ()
verifyX86 TgtLinuxX86_64 img = case verifyElfWithGot ElfPie ElfX86_64 img of
  Left err -> Left err
  Right _ -> Right ()
verifyX86 TgtWinAmd64 img = case verifyPeWithGot PeAmd64 PeExe img of
  Left err -> Left err
  Right _ -> Right ()
verifyX86 _ _ = Left "multiarch: x86 verification for non-x86 target"

-- | Link, emit, and verify an rv64 unit for the ELF target.
rv64Image :: MultiTarget -> CompiledRv64 -> CasStats -> IO (Either String TargetImage)
rv64Image tgt cx stats = case tgt of
  TgtLinuxRv64 -> case rv64LinkReachable cx of
    Left err -> return (Left err)
    Right _ -> case emitRv64Elf cx of
      Left err -> return (Left err)
      Right img -> case verifyRv64ElfPie img of
        Left err -> return (Left err)
        Right _ -> return (Right (TargetImage tgt img stats (crvEntry cx) (crvGotSyms cx)))
  _ -> return (Left "multiarch: rv64 unit for non-rv64 target")
