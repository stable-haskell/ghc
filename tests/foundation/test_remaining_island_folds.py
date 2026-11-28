#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-Q5-REMAINING-ISLANDS: fold residual `native-hs/*` micro-islands into domain packages.

Lane 6F extends the fold with eight more single-purpose islands
(`bcov2`, `demo-highlights`, `host-vm-ffi`, `hs-cpp`,
`multiarch-native`, `nofib-scaling`, `pure-jvm-suite`,
`stackage-conformance`) into `codegen` / `frontend-tools` / `driver`,
taking `native-hs/` from 28 down to 20 directories.

Batch 21 Slot 1B folds `probes/` and `self-hosted/` (plus its `Data/`
shim tree) into `driver/`, taking `native-hs/` from 21 down to 19
directories.

Batch 22 Slot 1B folds `core-sem-cas/` into `mstg/`, and `metadata/`
plus `boot/` into `driver/`, taking `native-hs/` from 20 down to 17
directories. `native-hs/got-info-table/` holds no stale remnants: it
was already retired (its `GotInfo*` members live in `codegen/`).

Lane 43 (qual-folds) folds `pkg-cas/` into `mstg/` (the CAS home:
`cas-ghc-lib`, `GHC.Core.Cas`, and `UnifiedGhcdDaemon` already import
`PkgCas*`), and the orphaned `ppc64-ncg/` plus `s390x-ncg/` ELF64 NCG
backends into `codegen/` (the NCG home alongside the `Arm64`/`Rv64`/
`X86_64` atoms and `multiarch-native`), taking `native-hs/` from 18
down to 15 directories.

Wave-1 `qual-folds` Slice 4 folds the live `image-writer/` island
(Batches 33-44 direct-image/code-sign/unwind/PE-chained/RELRO/universal/
DWARF lanes: 15 `ImageWriter*` modules with zero external importers)
into `codegen/` (the image-emission home alongside `ElfWriter`,
`MachOWriter`, `PeCoffWriter`, and `DirectImageWriterCheck`), taking
`native-hs/` from 16 down to 15 directories. The seven
`check-image-writer-*` Makefile targets and their triads keep working
from the unified home with the retired `-inative-hs/image-writer`
closure dropped.

Wave-1 `qual-folds` Slice 5 folds the live `pure-th/` island (the
hermetic PureTH metaprogramming engine: 12 `PureTh*` modules plus
`pure-th.cabal` and the `check`/`live` scripts, with one external
importer) into `mstg/` (the MSTG home alongside `MstgAst`,
`StgToMstgThHook`, and the earlier `pkg-cas` fold), taking
`native-hs/` from 15 down to 14 directories. The `ghc-pure-th` /
`pure-th-check` gates, the `ghc-jvm-umbrella` manifest, and the pureth
test lanes keep working from the unified home with the retired
`-inative-hs/pure-th` closure dropped.

Wave-1 `qual-folds` Slice 6 folds the live `ghc-jvm-umbrella/` island
(the cohesive `GhcJvmUmbrella` re-export surface over the unified
hierarchy: `GhcJvmUmbrella.hs`, `GhcJvmUmbrellaCheck.hs`, plus
`ghc-jvm-umbrella.cabal`, with zero external importers, zero Makefile
targets, and zero flag-sprawl registry rows) into `native-hs/mstg/`
(the MSTG home alongside `PureThAst`, `PkgCasFormat`,
`GHC.Core.Cas.SemHash`, and `GHC.Driver.DeclScc`, which the umbrella
already re-exports; its only out-of-home link is `GreenCst` in `ghcd/`,
already carried as a cabal `hs-source-dir`). The island had zero
filename collisions with `mstg/` and zero module renames, so the move
is a pure directory consolidation: the unified-GHC triad gate keeps
working from the unified home with the retired island directory
dropped, taking `native-hs/` from 14 down to 13 directories.

Wave-1 `qual-consolidation` Slice 7 folds the live `arm32/` island
(the ARMv7-A (A32) NCG backend: 35 `Arm32*`/`Elf32*`/`MstgToArm32Atoms`
modules with zero filename collisions in `codegen/`, zero module
renames, and one in-tree reader -- `PureThLiveProbe` in `mstg/`, whose
`pure-th.cabal` already carries `../codegen` alongside the retired
`../arm32` closure) into `native-hs/codegen/` (the NCG home alongside
the `Arm64`/`Rv64`/`X86_64` atoms and the earlier `ppc64-ncg`/`s390x-ncg`
folds). The three `check-arm32-*` Makefile targets keep working from
the unified home with the retired `-inative-hs/arm32` closure dropped,
taking `native-hs/` from 13 down to 12 directories.

Regression guard for INV-QUAL-001 island folding: the retired island
directories must stay gone, every folded file must exist under its
unified directory, the Makefile must carry the unified `-i` closures
and entry points, and no code reference may point at a retired island
path (`native-hs/<old>`, `../<old>`, or the Haddock-escaped
`native-hs\\/<old>` form).

Make target names (`check-mstg-ir`, `native-classfile-writer-check-build`,
`native-frontend-producer-check-build`, ...), build-product binary names
(`bin/mstg-omni-check`, `bin/x86_64-codegen-check`, ...), `BUILD_ROOT`
obj/dump directory names, the generated seed product name
(`frontend-producer-seeds.txt`), Haskell module names, and bare prose
mentions intentionally keep their historical names and are NOT
island-path references.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "native-hs/frontend-exec-binding",
    "native-hs/frontend-producer",
    "native-hs/mstg-ir",
    "native-hs/mstg-backend-bridge",
    "native-hs/mstg-omni",
    "native-hs/classfile-writer",
    "native-hs/image-writer",
    "native-hs/x86_64-codegen",
    "native-hs/riscv64-codegen",
    "native-hs/driver-slice",
    "native-hs/native-driver",
    "native-hs/cli-help",
    "native-hs/installed-resources",
    "native-hs/canonical-multibackend",
    "native-hs/got-info-table",
    "native-hs/legacy-hi-projector",
    "native-hs/artifact-abi",
    "native-hs/proc-adapter",
    "native-hs/prune",
    "native-hs/bcov2",
    "native-hs/demo-highlights",
    "native-hs/host-vm-ffi",
    "native-hs/hs-cpp",
    "native-hs/multiarch-native",
    "native-hs/nofib-scaling",
    "native-hs/pure-jvm-suite",
    "native-hs/stackage-conformance",
    "native-hs/probes",
    "native-hs/self-hosted",
    "native-hs/boot",
    "native-hs/core-sem-cas",
    "native-hs/metadata",
    "native-hs/pkg-cas",
    "native-hs/ppc64-ncg",
    "native-hs/s390x-ncg",
    "native-hs/pure-th",
    "native-hs/ghc-jvm-umbrella",
    "native-hs/arm32",
)

# Every file moved by the fold, grouped by unified directory.
REQUIRED_MEMBERS: dict[str, tuple[str, ...]] = {
    "native-hs/frontend-tools": (
        "HsCppCacheKey.hs",
        "HsCppCheck.hs",
        "NativeHsCpp.hs",
        "NativeUnlit.hs",
        "hs-cpp.cabal",
        "corpus/manifest.txt",
        "corpus/basic.hs",
        "FrontendExecBinding.hs",
        "FrontendExecBindingCheck.hs",
        "FrontendLinkerSupport.hs",
        "FrontendLinkerSupportCheck.hs",
        "FrontendProducer.hs",
        "FrontendProducerCheck.hs",
        "FrontendWrapperSupport.hs",
        "FrontendWrapperSupportCheck.hs",
        "README.md",
    ),
    "native-hs/mstg": (
        "pkg-cas.cabal",
        "PkgCasCheck.hs",
        "PkgCasDynamicTooCheck.hs",
        "PkgCasFormat.hs",
        "PkgCasHash.hs",
        "PkgCasP1CutoverCheck.hs",
        "PkgCasPhaseHook.hs",
        "PkgCasReader.hs",
        "PkgCasUnitLoader.hs",
        "PkgCasWriter.hs",
        "LegacyHiProjector.hs",
        "LegacyHiProjectorCheck.hs",
        "RealGhcHi.hs",
        "WayDynShim.hs",
        "JvmBootArchiveLower.hs",
        "JvmBootVerifyCheck.hs",
        "JvmClosureLower.hs",
        "JvmPrimopLower.hs",
        "JvmProductionLower.hs",
        "JvmPureRtsGen.hs",
        "JvmRtsAbi.hs",
        "MstgAst.hs",
        "MstgBackendBridgeCheck.hs",
        "MstgBridge.hs",
        "MstgCanonicalRtsCheck.hs",
        "MstgCheck.hs",
        "MstgCodec.hs",
        "MstgDriverPipeline.hs",
        "MstgEval.hs",
        "MstgLint.hs",
        "MstgMetamorphicFuzzCheck.hs",
        "mstg-omni.cabal",
        "MstgOmniAdapters.hs",
        "MstgOmniCheck.hs",
        "MstgOmniCorpus.hs",
        "MstgOmniMain.hs",
        "MstgOmniTarget.hs",
        "MstgOpt.hs",
        "MstgOptGeneral.hs",
        "MstgOptW41Check.hs",
        "CasBoot207.hs",
        "CasBoot207Check.hs",
        "MstgPipeMain.hs",
        "MstgToCilDll.hs",
        "MstgToJvmClass.hs",
        "AbiReusePlanner.hs",
        "ArtifactAbi.hs",
        "ArtifactAbiCheck.hs",
        "ArtifactAbiDriver.hs",
        "RepoAbiExtractor.hs",
        "WayErasure.hs",
        "PureThAst.hs",
        "PureThBcoV2Eval.hs",
        "PureThCasCache.hs",
        "PureThCheck.hs",
        "PureThCrossTarget.hs",
        "PureThDerive.hs",
        "PureThImpurityGate.hs",
        "PureThLiveProbe.hs",
        "PureThMain.hs",
        "PureThParser.hs",
        "PureThPipelineCheck.hs",
        "PureThReify.hs",
        "pure-th.cabal",
        "check-pure-th.sh",
        "pure-th-live.sh",
        "GhcJvmUmbrella.hs",
        "GhcJvmUmbrellaCheck.hs",
        "ghc-jvm-umbrella.cabal",
    ),
    "native-hs/codegen": (
        "Arm64MstgCodegen.hs",
        "CabalJvmSources.hs",
        "ClassFileWriter.hs",
        "ClassFileWriterCheck.hs",
        "CodeAtom.hs",
        "DirectImageWriterCheck.hs",
        "DirectNativeCasStore.hs",
        "DirectNativeCompilerMain.hs",
        "ElfVerifier.hs",
        "ElfWriter.hs",
        "EnvelopePackager.hs",
        "ExecutableJarAssembler.hs",
        "GotInfoLayout.hs",
        "GotInfoLlvmEmitter.hs",
        "GotInfoMachOPatcher.hs",
        "GotSplitInfoTableCheck.hs",
        "ghcd_posix_ipc.c",
        "GotImageSection.hs",
        "JarWriter.hs",
        "JstgWriter.hs",
        "MachOVerifier.hs",
        "MachOWriter.hs",
        "ModuleFastPathMethods.hs",
        "MstgDirectNativeCheck.hs",
        "MstgPhase0CutoverCheck.hs",
        "MstgToArm64Atoms.hs",
        "MstgToRv64Atoms.hs",
        "MstgToX86_64Atoms.hs",
        "PeCoffVerifier.hs",
        "PeCoffWriter.hs",
        "PureCompilerDaemon.hs",
        "PureCompilerMain.hs",
        "PureSourceToJar.hs",
        "Rv64BinaryEncode.hs",
        "Rv64CodegenCheck.hs",
        "Rv64DirectCompilerMain.hs",
        "Rv64ElfEmit.hs",
        "Rv64ElfVerifier.hs",
        "Rv64SimOracle.hs",
        "StockTestsuiteHc.hs",
        "W18ContractProbe.hs",
        "W18FastPathProbe.hs",
        "X86_64BinaryEncode.hs",
        "X86_64CodegenCheck.hs",
        "X86_64DirectCompilerMain.hs",
        "X86_64ImageEmit.hs",
        "X86_64SimOracle.hs",
        "bcov2.cabal",
        "BcoV2Ast.hs",
        "BcoV2Bundle.hs",
        "BcoV2Check.hs",
        "BcoV2Codec.hs",
        "BcoV2Interp.hs",
        "BcoV2Main.hs",
        "BcoV2Verifier.hs",
        "MstgToBcoV2.hs",
        "MstgToBcoV2Moves.hs",
        "check-hostvmffi.sh",
        "host-vm-ffi.cabal",
        "HostVmFfiAst.hs",
        "HostVmFfiCheck.hs",
        "HostVmFfiMain.hs",
        "HostVmFfiSurfaceParser.hs",
        "HostVmFfiVerifier.hs",
        "MstgToCilHostFfi.hs",
        "MstgToJvmHostFfi.hs",
        "MstgToWasmGcHostFfi.hs",
        "MultiArchCasStore.hs",
        "MultiArchNativeCheck.hs",
        "MultiArchNativeCompiler.hs",
        "MultiArchNativeMain.hs",
        "MultiArchTarget.hs",
        "Ppc64BinaryEncode.hs",
        "Ppc64Elf64Writer.hs",
        "Ppc64NcgCheck.hs",
        "Ppc64SimOracle.hs",
        "S390xBinaryEncode.hs",
        "S390xElf64Writer.hs",
        "S390xNcgCheck.hs",
        "S390xSimOracle.hs",
        "ImageWriterCodesign.hs",
        "ImageWriterCodesignCheck.hs",
        "ImageWriterDwarfDebug.hs",
        "ImageWriterDwarfDebugCheck.hs",
        "ImageWriterDwarfSections.hs",
        "ImageWriterDwarfSectionsCheck.hs",
        "ImageWriterElfAudit.hs",
        "ImageWriterElfRelr.hs",
        "ImageWriterElfRelrCheck.hs",
        "ImageWriterPeChained.hs",
        "ImageWriterPeChainedCheck.hs",
        "ImageWriterUniversal.hs",
        "ImageWriterUniversalCheck.hs",
        "ImageWriterUnwindBuildId.hs",
        "ImageWriterUnwindBuildIdCheck.hs",
        "Arm32BinaryEncode.hs",
        "Arm32CmmAst.hs",
        "Arm32CodeGen.hs",
        "Arm32CodeGen64.hs",
        "Arm32CodeGenAtomic.hs",
        "Arm32CodeGenCall.hs",
        "Arm32CodeGenFloat.hs",
        "Arm32Cond.hs",
        "Arm32Config.hs",
        "Arm32DirectCodegenCheck.hs",
        "Arm32DirectCompilerMain.hs",
        "Arm32Dwarf.hs",
        "Arm32ElfInterwork.hs",
        "Arm32ElfRelocLoader.hs",
        "Arm32ElfSimRunner.hs",
        "Arm32FloatPack.hs",
        "Arm32GraphColorRegAlloc.hs",
        "Arm32Imm.hs",
        "Arm32Instr.hs",
        "Arm32LinearRegAlloc.hs",
        "Arm32LrAudit.hs",
        "Arm32NcgCheck.hs",
        "Arm32Peephole.hs",
        "Arm32Phase0And5LiveCheck.hs",
        "Arm32Ppr.hs",
        "Arm32Regs.hs",
        "Arm32RelocEncode.hs",
        "Arm32RelocUnwindCheck.hs",
        "Arm32SimOracle.hs",
        "Arm32Thumb2GotEval.hs",
        "Arm32ToolchainDetect.hs",
        "Arm32UnwindTables.hs",
        "Elf32Verifier.hs",
        "Elf32Writer.hs",
        "MstgToArm32Atoms.hs",
    ),
    "native-hs/driver": (
        "CanonicalMultibackendCompile.hs",
        "AtomicOutput.hs",
        "AtomicOutputCheck.hs",
        "BootArchiveReuse.hs",
        "BootArchiveReuseCheck.hs",
        "CliHelpAndCompletions.hs",
        "CliHelpAndCompletionsCheck.hs",
        "DriverAtUseCheck.hs",
        "DriverBinding.hs",
        "DriverSlice.hs",
        "DriverSliceCheck.hs",
        "InstalledResources.hs",
        "InstalledResourcesCheck.hs",
        "NativeDriverMain.hs",
        "PlannerResourceCheck.hs",
        "ProjectedProductionOps.hs",
        "ResourceAdmission.hs",
        "ResourceAdmissionCheck.hs",
        "SourceToJar.hs",
        "SourceToJarCheck.hs",
        "SourceToJarVerifierCheck.hs",
        "ToolRuntimeRootsCheck.hs",
        "Capture.hs",
        "CaptureCheck.hs",
        "ProcAdapter.hs",
        "ProcAdapterCheck.hs",
        "SupervisedCapture.hs",
        "SupervisedCaptureCheck.hs",
        "SupervisedCaptureLiveCheck.hs",
        "SupervisedCaptureReapFallbackCheck.hs",
        "fixtures-supervised-capture/README.md",
        "fixtures-supervised-capture/fixture.py",
        "PruneCore.hs",
        "PruneCoreCheck.hs",
        "PruneStage.hs",
        "PruneStageCheck.hs",
        "NativePruneStageCheck.hs",
        "PruneStageJavaCheck.hs",
        "demo-highlights.cabal",
        "DemoHighlightsAccept.hs",
        "DemoHighlightsBuilder.hs",
        "DemoHighlightsCatalog.hs",
        "DemoHighlightsCheck.hs",
        "DemoHighlightsCli.hs",
        "DemoHighlightsMain.hs",
        "DemoHighlightsPins.hs",
        "NofibScalingCheck.hs",
        "NofibScalingCorpus.hs",
        "NofibScalingRunner.hs",
        "PureJvmBootLinker.hs",
        "PureJvmSuiteCheck.hs",
        "PureJvmSuiteRunner.hs",
        "PureJvmWorkloadCorpus.hs",
        "stackage-conformance.cabal",
        "StackageBuilder.hs",
        "StackageCabalParser.hs",
        "StackageClassifier.hs",
        "StackageConformanceCheck.hs",
        "StackageConformanceMain.hs",
        "StackageDagPlanner.hs",
        "StackageDiffTriage.hs",
        "StackageDiffTriageMain.hs",
        "StackageDrivers.hs",
        "StackageHashUtil.hs",
        "StackagePixelFacet.hs",
        "StackageProcess.hs",
        "StackageReportEmitter.hs",
        "StackageSnapshotModel.hs",
        "StackageTestRunner.hs",
        "check_oracle.py",
        "check_prune_plan_oracle.py",
        "README-metadata-reachability.md",
        "LinkMetadata.hs",
        "LinkMetadataCheck.hs",
        "Main.hs",
        "MetadataPruneCompact.hs",
        "MetadataPruneCompactCheck.hs",
        "MetadataPruneEnvelope.hs",
        "MetadataPruneMain.hs",
        "MetadataPruneMemDiag.hs",
        "MetadataPruneMemDiagCheck.hs",
        "MetadataPruneMemDiagPhaseAlloc.hs",
        "MetadataPrunePlan.hs",
        "MetadataPrunePlanCheck.hs",
        "MetadataPruneTiming.hs",
        "MetadataPruneTimingCheck.hs",
        "MetadataPruneTransport.hs",
        "MetadataPruneTransportCheck.hs",
        "MetadataReachability.hs",
        "MetadataReachabilityCheck.hs",
        "fixtures-link-metadata/Main.link.json",
        "fixtures-metadata-prune-transport/entry.json",
        "fixtures-metadata-reachability/cases.json",
        "BootCanonicalJson.hs",
        "BootCanonicalJsonCheck.hs",
        "BootCanonicalJsonProbe.hs",
        "BootFullValidationCheck.hs",
        "BootEnvelopeCensus.hs",
        "BootEnvelopeCensusCheck.hs",
        "BootEnvelopeCensusProbe.hs",
        "BootPhaseTiming.hs",
        "BootPhaseTimingCheck.hs",
        "BootPhaseTimingFallbackCheck.hs",
        "PHASEMAP.md",
        "BootNativeGate.hs",
        "BootNativeGateCheck.hs",
        "BootNativeMint.hs",
        "BootNativeReceipt.hs",
        "BootNativeReceiptCheck.hs",
        "BootValidation.hs",
        "BootValidationCheck.hs",
        "BootValidatorCleanupOwnedCheck.hs",
        "BootValidatorCli.hs",
        "BootValidatorCliCheck.hs",
        "BootValidatorDiagCheck.hs",
        "BootValidatorLaunch.hs",
        "BootValidatorRun.hs",
        "BootValidatorRunCheck.hs",
        "BootValidatorSnapshot.hs",
        "BootValidatorSnapshotTimingCheck.hs",
        "BootValidatorPolicyFile.hs",
        "BootValidatorPolicyFileCheck.hs",
        "BootValidatorSandbox.hs",
        "BootValidatorSandboxCheck.hs",
        "CompilerFrontendPipePolicy.hs",
        "CompilerFrontendPolicyCheck.hs",
        "CompilerPolicy.hs",
        "CompilerPolicyCheck.hs",
        "StagePolicyIO.hs",
        "StagePolicyIOCheck.hs",
        "fixtures-boot/synthetic-schema.json",
        "fixtures-boot/sample-a.json",
        "ResourceDigestBatch.hs",
        "ResourceDigestBatchCheck.hs",
        "SchemaProbe.hs",
        "SchemaProbeCheck.hs",
        "SchemaProbeInput.hs",
        "SchemaWorkCheck.hs",
        "StagePolicyOsProbe.hs",
        "StagePolicyOsProbeCheck.hs",
        "README-resource-digest-batch.md",
        "README-schema-probe.md",
        "fixtures-stage-policy-os-probe/os-probe/StagePolicyOsProbeFixture.java",
        "SelfHostedCompilerMain.hs",
        "stage2-shims/Data/ByteString.hs",
        "stage2-shims/Data/ByteString/Builder.hs",
        "stage2-shims/Data/IntMap/Strict.hs",
        "stage2-shims/Data/IntSet.hs",
        "stage2-shims/Data/Map/Strict.hs",
        "stage2-shims/Data/Set.hs",
    ),
}

OLD_ALTERNATION = (
    "frontend-exec-binding|frontend-producer|mstg-ir|mstg-backend-bridge|"
    "mstg-omni|classfile-writer|image-writer|x86_64-codegen|riscv64-codegen|"
    "driver-slice|native-driver|cli-help|installed-resources|"
    "canonical-multibackend|got-info-table|legacy-hi-projector|"
    "artifact-abi|proc-adapter|prune|"
    "bcov2|demo-highlights|host-vm-ffi|hs-cpp|"
    "multiarch-native|nofib-scaling|pure-jvm-suite|stackage-conformance|"
    "probes|self-hosted|"
    "boot|core-sem-cas|metadata|"
    "pkg-cas|ppc64-ncg|s390x-ncg|"
    "pure-th|ghc-jvm-umbrella|"
    "arm32"
)

STALE_RES = (
    re.compile(r"native-hs/(?:" + OLD_ALTERNATION + r")(?![A-Za-z0-9_-])"),
    re.compile(r"native-hs\\/(?:" + OLD_ALTERNATION + r")(?![A-Za-z0-9_-])"),
    re.compile(r"(?<![A-Za-z0-9_.-])\.\./(?:" + OLD_ALTERNATION + r")(?![A-Za-z0-9_-])"),
)

SELF = "tests/foundation/test_remaining_island_folds.py"
# Sibling INV-QUAL-001 guards intentionally name retired island paths too,
# and the flag-sprawl audit names a synthetic `native-hs/boot/FixtureEngine.hs`
# phantom path that never existed on disk.
GUARD_FILES = frozenset(
    {
        SELF,
        "tests/foundation/test_prune_island_fold.py",
        "tests/foundation/test_probes_island_fold.py",
        "tests/foundation/test_q5_domain_final_fold.py",
        "tests/foundation/test_batch21_slot1b_folds_triad.py",
        "tests/foundation/test_boot_island_fold.py",
        "tests/foundation/test_mstg_pipeline_island_fold.py",
        "tests/foundation/test_cas_boot207_triad.py",
        "tests/foundation/test_flag_sprawl_audit.py",
        "tests/foundation/test_batch22_slot1b_folds_triad.py",
        "tests/foundation/test_lane07_qual_folds_flags_triad.py",
        "tests/foundation/test_qual_folds_slice4_triad.py",
        "tests/foundation/test_qual_folds_slice5_triad.py",
        "tests/foundation/test_qual_folds_slice6_triad.py",
        "tests/foundation/test_qual_unified_ghc_triad.py",
        "tests/foundation/test_qual_flags_retirement_s4_triad.py",
        "tests/foundation/test_qual_consolidation_s7_triad.py",
        "tests/foundation/test_qual_consolidation_s8_triad.py",
    }
)


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs"):
        for suffix in (".py", ".hs", ".sh", ".md", ".cabal", ".c"):
            files.extend((ROOT / base).rglob(f"*{suffix}"))
    return [f for f in files if f.is_file()]


class RemainingIslandFoldTests(unittest.TestCase):
    def test_retired_islands_absent(self) -> None:
        for rel in RETIRED:
            self.assertFalse(
                (ROOT / rel).exists(), f"retired island still present: {rel}"
            )

    def test_unified_directories_carry_every_folded_file(self) -> None:
        for unified, members in REQUIRED_MEMBERS.items():
            self.assertTrue(
                (ROOT / unified).is_dir(), f"missing unified dir: {unified}/"
            )
            for name in members:
                self.assertTrue(
                    (ROOT / unified / name).is_file(),
                    f"missing folded member: {unified}/{name}",
                )

    def test_makefile_uses_unified_includes(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for flag in (
            "-inative-hs/frontend-tools",
            "-inative-hs/mstg",
            "-inative-hs/codegen",
            "-inative-hs/driver",
        ):
            self.assertIn(flag, text)
        for old in (
            "frontend-exec-binding",
            "frontend-producer",
            "mstg-ir",
            "mstg-backend-bridge",
            "mstg-omni",
            "classfile-writer",
            "image-writer",
            "x86_64-codegen",
            "riscv64-codegen",
            "driver-slice",
            "native-driver",
            "cli-help",
            "installed-resources",
            "canonical-multibackend",
            "got-info-table",
            "legacy-hi-projector",
            "artifact-abi",
            "proc-adapter",
            "prune",
            "bcov2",
            "demo-highlights",
            "host-vm-ffi",
            "hs-cpp",
            "multiarch-native",
            "nofib-scaling",
            "pure-jvm-suite",
            "stackage-conformance",
            "probes",
            "self-hosted",
            "boot",
            "core-sem-cas",
            "metadata",
            "pkg-cas",
            "ppc64-ncg",
            "s390x-ncg",
            "pure-th",
            "ghc-jvm-umbrella",
            "arm32",
        ):
            self.assertNotRegex(text, r"-inative-hs/" + old + r"(?![A-Za-z0-9_-])")

    def test_makefile_entry_points_moved(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for entry in (
            "native-hs/frontend-tools/FrontendProducerCheck.hs",
            "native-hs/mstg/MstgCheck.hs",
            "native-hs/mstg/MstgPipeMain.hs",
            "native-hs/codegen/ClassFileWriterCheck.hs",
            "native-hs/codegen/DirectImageWriterCheck.hs",
            "native-hs/codegen/GotSplitInfoTableCheck.hs",
            "native-hs/driver/InstalledResourcesCheck.hs",
            "native-hs/driver/SourceToJarCheck.hs",
            "native-hs/driver/StackageConformanceMain.hs",
            "native-hs/driver/StackageConformanceCheck.hs",
            "native-hs/driver/DemoHighlightsMain.hs",
            "native-hs/driver/DemoHighlightsCheck.hs",
            "native-hs/driver/PureJvmSuiteRunner.hs",
            "native-hs/driver/PureJvmSuiteCheck.hs",
            "native-hs/codegen/MultiArchNativeMain.hs",
            "native-hs/codegen/MultiArchNativeCheck.hs",
            "native-hs/codegen/ImageWriterCodesignCheck.hs",
            "native-hs/codegen/ImageWriterDwarfSectionsCheck.hs",
            "native-hs/codegen/Arm32NcgCheck.hs",
            "native-hs/codegen/Arm32DirectCompilerMain.hs",
            "native-hs/codegen/Arm32DirectCodegenCheck.hs",
            "native-hs/driver/CanonicalMultibackendCompile.hs",
            "native-hs/driver/BootValidationCheck.hs",
            "native-hs/driver/BootNativeGateCheck.hs",
            "native-hs/driver/MetadataPruneTransportCheck.hs",
            "native-hs/driver/MetadataPruneMain.hs",
            "native-hs/mstg/ArtifactAbiCheck.hs",
            "native-hs/driver/SupervisedCaptureCheck.hs",
            "native-hs/driver/PruneStageJavaCheck.hs",
            "native-hs/driver/NativePruneStageCheck.hs",
            "native-hs/driver/ResourceDigestBatchCheck.hs",
            "native-hs/driver/StagePolicyOsProbeCheck.hs",
            "native-hs/driver/SchemaProbeCheck.hs",
            "native-hs/driver/SchemaWorkCheck.hs",
        ):
            self.assertIn(entry, text)

    def test_no_stale_island_references_in_code(self) -> None:
        stale: list[str] = []
        for path in _code_files():
            rel = str(path.relative_to(ROOT))
            if rel in GUARD_FILES:
                continue  # these guards intentionally name the retired dirs
            for i, line in enumerate(
                path.read_text(encoding="utf-8").splitlines(), 1
            ):
                if any(rx.search(line) for rx in STALE_RES):
                    stale.append(f"{rel}:{i}:{line.strip()[:100]}")
        self.assertEqual(stale, [])


if __name__ == "__main__":
    unittest.main()
