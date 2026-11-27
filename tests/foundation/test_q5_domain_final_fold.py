#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WO-Q5-DOMAIN-FINAL: fold final domain micro-islands into unified packages.

Batch 21 Slot 1B history: `native-hs/self-hosted/` (plus its `Data/`
shim tree) is folded into `native-hs/driver/`; every other unified home
below is untouched.

Batch 22 Slot 1B history: `native-hs/metadata/` (link metadata plus the
prune transport/envelope/timing/reachability family) is folded into
`native-hs/driver/`, where its consumers (`PruneCore`, `PruneStage`,
`SourceToJar`, `NativeDriverMain`) already live.

Regression guard for INV-QUAL-001 island folding: the retired island
directories must stay gone, every folded file must exist under its
unified directory (README/fixture collisions resolved with per-source
prefixes following the probes precedent), the Makefile must carry the
unified `-i` closures and entry points, and no code reference may point
at a retired island path (`native-hs/<old>`, `../<old>`, or the
Haddock-escaped `native-hs\\/<old>` form).

Make target names (`check-clr-driver`, `check-wasmgc-phase2`,
`check-llvm-proto`, ...), build-product binary names
(`bin/clr-driver-check`, `bin/wasmgc-phase2-check`, ...), `BUILD_ROOT`
obj/dump directory names, Haskell module names, and bare prose
mentions intentionally keep their historical names and are NOT
island-path references.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "native-hs/clr-aot",
    "native-hs/clr-bench",
    "native-hs/clr-driver",
    "native-hs/clr-live-bench",
    "native-hs/wasmgc-jsffi",
    "native-hs/wasmgc-link",
    "native-hs/wasmgc-live",
    "native-hs/llvm-phaseb-suite",
    "native-hs/llvm-proto",
    "native-hs/bitcode-pipe",
    "native-hs/link-metadata",
    "native-hs/metadata-prune-transport",
    "native-hs/metadata-reachability",
    "native-hs/metadata",
    "native-hs/self-hosted-shims",
    "native-hs/self-hosted",
)

# Every file moved by the fold, grouped by unified directory.
REQUIRED_MEMBERS: dict[str, tuple[str, ...]] = {
    "native-hs/clr": (
        "CabalClrSources.hs",
        "ClrAotSingleCapOpt.hs",
        "ClrBenchCheck.hs",
        "ClrBenchCorpus.hs",
        "ClrBenchMain.hs",
        "ClrCompilerDaemon.hs",
        "ClrCompilerMain.hs",
        "ClrDriverAndFfiCheck.hs",
        "ClrFfiLowering.hs",
        "ClrIlcPipeline.hs",
        "ClrLiveBenchCorpus.hs",
        "ClrLiveCheck.hs",
        "ClrLiveExeEmitter.hs",
        "ClrLiveKernelCommon.hs",
        "ClrLiveKernelsTier1.hs",
        "ClrLiveKernelsTier2.hs",
        "ClrLiveKernelsTier2b.hs",
        "ClrLiveKernelsTier3.hs",
        "ClrLiveKernelsTier4.hs",
        "ClrLiveMain.hs",
        "ClrLiveNofibCorpus.hs",
        "ClrLiveNofibKernels.hs",
        "ClrLiveRunner.hs",
        "ClrNofibHarness.hs",
        "ClrNofibLiveExe.hs",
        "ClrNofibLiveMain.hs",
        "ClrPerfJsonEmitter.hs",
        "ClrPhase4AotAndNofibCheck.hs",
        "ClrTargetInfo.hs",
        "ClrTelemetryProfiler.hs",
    ),
    "native-hs/wasmgc": (
        "check-jsffi.sh",
        "WasmGcBenchCorpus.hs",
        "WasmGcBenchMain.hs",
        "WasmGcBenchRun.hs",
        "WasmGcJsFfiAst.hs",
        "WasmGcJsFfiCheck.hs",
        "WasmGcJsFfiLower.hs",
        "WasmGcJsFfiMain.hs",
        "WasmGcJsStringBuiltins.hs",
        "WasmGcLiveBenchCorpus.hs",
        "WasmGcLiveCheck.hs",
        "WasmGcLiveJson.hs",
        "WasmGcLiveMain.hs",
        "WasmGcLiveNofibCorpus.hs",
        "WasmGcLiveRunner.hs",
        "WasmGcLiveWasiEmitter.hs",
        "WasmGcMjsEmitter.hs",
        "WasmGcMstgJsFfi.hs",
        "WasmGcMultiLinker.hs",
        "WasmGcPhase2Check.hs",
        "WasmGcPhase2Emitter.hs",
        "WasmGcPhase2Sim.hs",
        "WasmGcPhase2Verifier.hs",
        "WasmGcTailAndWasiAst.hs",
    ),
    "native-hs/llvm": (
        "BitcodeLinter.hs",
        "BitcodeOpt.hs",
        "BitcodePipeCheck.hs",
        "BitcodePipeMain.hs",
        "BitcodeSexpr.hs",
        "BitstreamReader.hs",
        "LlvmBitcodeReader.hs",
        "LlvmCastEliminator.hs",
        "LlvmIrQualityAudit.hs",
        "LlvmPhaseBExpandedCheck.hs",
        "LlvmPhaseBExpandedCorpus.hs",
        "LlvmPhaseBExpandedCorpus2.hs",
        "LlvmPhaseBExpandedCorpus3.hs",
        "LlvmPhaseBExpandedEmitter.hs",
        "LlvmPhaseBExpandedMain.hs",
        "LlvmPhaseBExpandedRunner.hs",
        "LlvmPhaseBNofibSuite.hs",
        "LlvmProtoCheck.hs",
        "LlvmProtoTable.hs",
        "LlvmTypedClosureBuilder.hs",
        "cbits/wo60_clock.c",
        "cbits/wo60_ffi_helper.c",
    ),
    "native-hs/driver": (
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
        "fixtures-link-metadata/Ord.link.json",
        "fixtures-link-metadata/Parent.link.json",
        "fixtures-link-metadata/PROVENANCE.txt",
        "fixtures-metadata-prune-transport/dupkey.json",
        "fixtures-metadata-prune-transport/entry.json",
        "fixtures-metadata-prune-transport/main.link.json",
        "fixtures-metadata-prune-transport/PROVENANCE.txt",
        "fixtures-metadata-prune-transport/unicode.json",
        "fixtures-metadata-prune-transport/unsorted.json",
        "fixtures-metadata-prune-transport/util.link.json",
        "SelfHostedCompilerMain.hs",
        # Base-only Stage-2 container/ByteString shims: nested under
        # `stage2-shims/` so the `-i driver` root keeps resolving
        # `Data.*` to the packages every driver-closure recipe needs.
        "stage2-shims/Data/ByteString.hs",
        "stage2-shims/Data/ByteString/Builder.hs",
        "stage2-shims/Data/IntMap/Strict.hs",
        "stage2-shims/Data/IntSet.hs",
        "stage2-shims/Data/Map/Strict.hs",
        "stage2-shims/Data/Set.hs",
    ),
}

# Spot-checks for the large reachability fixture tree (full listing
# would be 70+ entries; presence of the tree plus boundary members
# pins the move).
REACHABILITY_FIXTURES = (
    "fixtures-metadata-reachability/cases.json",
    "fixtures-metadata-reachability/entry-only.json",
    "fixtures-metadata-reachability/no-manifests.json",
    "fixtures-metadata-reachability/prune-plan/cases.json",
    "fixtures-metadata-reachability/prune-plan/static-defs-empty-array.json",
)

OLD_ALTERNATION = (
    "clr-aot|clr-bench|clr-driver|clr-live-bench|"
    "wasmgc-jsffi|wasmgc-link|wasmgc-live|"
    "llvm-phaseb-suite|llvm-proto|bitcode-pipe|"
    "link-metadata|metadata-prune-transport|metadata-reachability|"
    "self-hosted-shims|self-hosted|metadata"
)

STALE_RES = (
    re.compile(r"native-hs/(?:" + OLD_ALTERNATION + r")(?![A-Za-z0-9_-])"),
    re.compile(r"native-hs\\/(?:" + OLD_ALTERNATION + r")(?![A-Za-z0-9_-])"),
    re.compile(r"(?<![A-Za-z0-9_.-])\.\./(?:" + OLD_ALTERNATION + r")(?![A-Za-z0-9_-])"),
)

SELF = "tests/foundation/test_q5_domain_final_fold.py"
# Sibling INV-QUAL-001 guards intentionally name the retired island paths too.
GUARD_FILES = frozenset(
    {
        SELF,
        "tests/foundation/test_probes_island_fold.py",
        "tests/foundation/test_remaining_island_folds.py",
        "tests/foundation/test_batch21_slot1b_folds_triad.py",
        "tests/foundation/test_batch22_slot1b_folds_triad.py",
    }
)


def _code_files() -> list[Path]:
    files = [ROOT / "Makefile"]
    for base in ("scripts", "tests", "native-hs"):
        for suffix in (".py", ".hs", ".sh", ".md", ".cabal", ".c"):
            files.extend((ROOT / base).rglob(f"*{suffix}"))
    return [f for f in files if f.is_file()]


class DomainFinalFoldTests(unittest.TestCase):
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
        for name in REACHABILITY_FIXTURES:
            self.assertTrue(
                (ROOT / "native-hs/driver" / name).is_file(),
                f"missing folded member: native-hs/driver/{name}",
            )

    def test_makefile_uses_unified_includes(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for flag in (
            "-inative-hs/clr",
            "-inative-hs/wasmgc",
            "-inative-hs/llvm",
            "-inative-hs/driver",
        ):
            self.assertIn(flag, text)
        for old in (
            "clr-aot",
            "clr-bench",
            "clr-driver",
            "clr-live-bench",
            "wasmgc-jsffi",
            "wasmgc-link",
            "wasmgc-live",
            "llvm-phaseb-suite",
            "llvm-proto",
            "bitcode-pipe",
            "link-metadata",
            "metadata-prune-transport",
            "metadata-reachability",
            "metadata",
            "self-hosted-shims",
        ):
            self.assertNotRegex(text, r"-inative-hs/" + old + r"(?![A-Za-z0-9_-])")

    def test_makefile_entry_points_moved(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        for entry in (
            "native-hs/clr/ClrDriverAndFfiCheck.hs",
            "native-hs/wasmgc/WasmGcPhase2Check.hs",
            "native-hs/llvm/BitcodePipeCheck.hs",
            "native-hs/llvm/LlvmProtoCheck.hs",
            "native-hs/driver/MetadataPruneTransportCheck.hs",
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
