#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Longitudinal Managed/Native performance dashboard (log10 scale).

Maintains ``docs/reports/perf-history.json`` (a time-series ledger of
benchmark snapshots), ingests the historical Markdown baseline
(``lode/BENCHMARK-BASELINE-RESULTS-2026-11.md``), JSON output from
``scripts/run_native_vs_jvm_bench.py`` (``summary.json``), and JSON output
from ``scripts/run_nofib.py`` (``nofib-baseline.json``), and renders:

- ``docs/reports/PERF-DASHBOARD.md`` (log-scale ASCII charts + mermaid)
- ``docs/reports/perf-dashboard.html`` (self-contained interactive SVG)

Scale invariant: every ratio axis is ``log10(Target/Native)`` so that 1.5x
and 800x cells stay legible on the same chart. Parity (1x) is 0.0.

Zero/negative runtimes, ``n/a`` / ``unresolved`` cells, and
oracle-failed / ``blocked:*`` benchmarks are excluded from every
geometric mean and log computation (INV-TEST-002, INV-TEST-003) without
raising ``ValueError: math domain error`` or ``ZeroDivisionError``.
"""
from __future__ import annotations

import argparse
import colorsys
import datetime
import hashlib
import json
import math
import os
import re
import sys
from pathlib import Path
from xml.sax.saxutils import escape as xml_escape

try:
    from scripts import compiler_variants as _compiler_variants
    CANONICAL_VARIANT_KEYS: tuple[str, ...] = _compiler_variants.VARIANT_ORDER
except Exception:  # direct scripts/ execution or missing registry module
    try:
        import compiler_variants as _compiler_variants  # type: ignore[no-redef]
        CANONICAL_VARIANT_KEYS = _compiler_variants.VARIANT_ORDER
    except Exception:
        CANONICAL_VARIANT_KEYS = (
            "stock", "stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
            "temurin-jar", "temurin-ncg", "temurin-llvm", "graal-jar",
            "ghc-ng-wasmgc", "ghc-ng-clr",
        )

#: Alias spelling for callers that expect the runner-style name.
CANONICAL_VARIANTS = CANONICAL_VARIANT_KEYS


def require_canonical_variant(variant: object) -> str:
    """Return *variant* iff it is an exact COMPILER-VARIANTS.md key.

    No normalization: aliases (``jvm``, ``temurin``, ``graal``,
    ``hotspot``, ``ghc-ng``, source-tree names), case/whitespace
    variants, and non-strings fail closed with ``ValueError``.
    Note this validates compiler-variant keys, NOT the per-cell
    benchmark ``variant`` field (``default``, ``int64``, ...).
    """
    if not isinstance(variant, str) or variant not in CANONICAL_VARIANT_KEYS:
        raise ValueError(
            f"unrecognized compiler variant {variant!r}: want exact "
            f"canonical key (one of {', '.join(CANONICAL_VARIANT_KEYS)}); "
            "aliases are not accepted")
    return variant


try:
    from scripts.perf_nofib_scaling import (
        DEFAULT_SCALING_JSON,
        load_nofib_scaling_data,
        render_nofib_scaling_html,
        render_nofib_scaling_md,
    )
except ImportError:
    from perf_nofib_scaling import (  # type: ignore[no-redef]
        DEFAULT_SCALING_JSON,
        load_nofib_scaling_data,
        render_nofib_scaling_html,
        render_nofib_scaling_md,
    )

try:
    from scripts.dashboard_chrome import (
        annotate_client_js as _annotate_client_js,
        chrome_css as _chrome_css,
        redact_toggle_js as _redact_toggle_js,
        render_cockpit_nav as _render_cockpit_nav,
        live_client_js as _live_client_js,
        theme_toggle_js as _theme_toggle_js,
    )
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    from dashboard_chrome import (
        annotate_client_js as _annotate_client_js,
        chrome_css as _chrome_css,
        redact_toggle_js as _redact_toggle_js,
        render_cockpit_nav as _render_cockpit_nav,
        live_client_js as _live_client_js,
        theme_toggle_js as _theme_toggle_js,
    )

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_HISTORY = ROOT / "docs" / "reports" / "perf-history.json"
DEFAULT_MD_OUT = ROOT / "docs" / "reports" / "PERF-DASHBOARD.md"
DEFAULT_HTML_OUT = ROOT / "docs" / "reports" / "perf-dashboard.html"
SUITE_MANIFEST = ROOT / "benchmarks" / "suite" / "manifest.json"

SCHEMA_VERSION = 1
SCALE = "log10"

# Pre-Wave-1/2 baseline identity (lode/BENCHMARK-BASELINE-RESULTS-2026-11.md,
# captured on feat/bench-full-jvm-campaign before the Wave 1 + Wave 2 merges).
PRE_WAVE1_ID = "2026-11-09-pre-wave1"
PRE_WAVE1_COMMIT = "d860ad7db"
PRE_WAVE1_LABEL = "Pre-Wave-1/2 baseline (feat/bench-full-jvm-campaign)"
PRE_WAVE1_TIMESTAMP = "2026-11-09T00:00:00Z"

# Short ``wave-N`` display labels for snapshot ids.
#
# ``<date>-pre-wave1`` (any ``pre-wave*``) renders as ``baseline``;
# ``.*post-wave(\d+).*`` renders as ``wave-N``. Arbitrary synthetic ids
# that match neither pattern (e.g. ``"W" * 64`` or Unicode probes in the
# bounding-box unit tests) pass through unchanged so those tests keep
# exercising the exact truncation geometry they were written for.
_PRE_WAVE_RE = re.compile(r"pre-wave\s*(\d*)", re.IGNORECASE)
# Optional wave suffix: ``post-wave22c``, ``post-wave22b``, ``post-wave22a``,
# ``post-wave22-gate`` / ``post-wave22gate``. The suffix must be immediately
# attached to the digits (an optional single hyphen) and must NOT be followed
# by more alphanumerics, so ``post-wave5-darwin3`` still maps to ``wave-5``
# while ``post-wave22-gate`` maps to ``wave-22-gate``.
_POST_WAVE_RE = re.compile(
    r"post-wave\s*(\d+)(?:-?([a-z]+))?(?![a-z0-9])", re.IGNORECASE
)


def _wave_base_label(snap_id: str) -> str | None:
    """Base wave label for *snap_id*, or None when it is not wave-like."""
    if not isinstance(snap_id, str):
        return None
    pre = _PRE_WAVE_RE.search(snap_id)
    if pre:
        digits = pre.group(1)
        if digits in ("", "1"):
            return "baseline"
        return "wave-0"
    post = _POST_WAVE_RE.search(snap_id)
    if post:
        try:
            number = int(post.group(1))
        except ValueError:
            return None
        suffix = (post.group(2) or "").lower()
        if not suffix:
            return f"wave-{number}"
        # Single-letter sub-waves attach directly (``post-wave22c`` ->
        # ``wave-22c``); word suffixes keep their hyphen
        # (``post-wave22-gate`` -> ``wave-22-gate``).
        if len(suffix) == 1:
            return f"wave-{number}{suffix}"
        return f"wave-{number}-{suffix}"
    return None


def short_wave_label(
    snap_id: str, seen_counts: dict[str, int] | None = None
) -> str:
    """Ultra-short display label for a snapshot id.

    ``pre-wave1`` -> ``"baseline"``; ``post-waveN`` -> ``"wave-N"``.
    Ids that match neither pattern return unchanged (fallback for
    synthetic bounding-box / Unicode unit-test ids).

    When *seen_counts* is supplied, duplicate base labels are
    disambiguated online: the first keeps the base (``wave-5``), later
    ones gain an ultra-short letter suffix (``wave-5b``, ``wave-5c``).
    Non-wave fallback ids never consume counts, so repeated ``"W"*64``
    probes keep returning the identical string.
    """
    base = _wave_base_label(snap_id)
    if base is None:
        return snap_id
    if seen_counts is None:
        return base
    count = seen_counts.get(base, 0)
    seen_counts[base] = count + 1
    if count == 0:
        return base
    return f"{base}{chr(ord('a') + count)}"


def snapshot_short_labels(snapshots: list[dict]) -> list[str]:
    """Short display labels for *snapshots* in order (shared counts)."""
    seen: dict[str, int] = {}
    return [
        short_wave_label(str(s.get("id", "")), seen_counts=seen)
        for s in snapshots
    ]


# Classifications that never qualify as paired measurements, even with a
# positive ratio and >= 2 blocks (INV-TEST-002). ``blocked:*`` prefixes are
# handled by startswith check in _is_bad_classification.
_BAD_CLASSIFICATIONS = frozenset(
    {"unresolved", "failed", "error", "missing", "n/a"}
)


def _is_bad_classification(value: object) -> bool:
    """True when a cell classification marks the cell as unusable."""
    if not isinstance(value, str):
        return False
    token = value.strip().lower()
    if not token:
        return False
    if token in _BAD_CLASSIFICATIONS:
        return True
    return token.startswith("blocked")


# Log ticks used across ASCII/Markdown/mermaid outputs.
LOG_TICKS_MD = (1.0, 2.0, 5.0, 10.0, 20.0, 50.0, 100.0, 500.0, 1000.0, 2000.0)
# Extra mid ticks for the HTML dumbbell chart.
LOG_TICKS_HTML = (
    1.0, 2.0, 5.0, 10.0, 25.0, 50.0, 100.0, 250.0, 500.0, 1000.0, 2000.0,
)
# Sub-parity ticks for the dumbbell chart so <1x cells (including sub-0.25x
# multi-backend ratios) sit cleanly inside the plot region.
LOG_TICKS_DUMBELL = (0.01, 0.05, 0.1, 0.25, 0.5) + LOG_TICKS_HTML
# Top of the log axis: log10(2000) so cells above 1000x (e.g. 1201.46x)
# map strictly above the 1000x tick instead of clamping onto it.
_MAX_LOG10 = math.log10(2000.0)

_OK_NOFIB_STATUS = "ok (byte-identical)"
_UNPAIRED_TOKENS = {"n/a", "na", "none", "null", "unresolved", "missing", "—", "-", ""}

# Curated high-level compiler & RTS optimization summaries per wave.
# Keys are short labels (``baseline``, ``wave-2`` .. ``wave-15``).
# Renderers look up the disambiguated short label's base (``wave-5b`` ->
# ``wave-5``) and fall back to ``snap["label"]`` for unknown futures.
WAVE_OPTIMIZATIONS: dict[str, str] = {
    "baseline": (
        "Initial full-backend JVM baseline before optimization waves "
        "(boxing closures, reflective/table dispatch, `BigInteger` "
        "conversions, G1GC 12B headers)."
    ),
    "wave-2": (
        "Wave 1 + Wave 2 — direct tail-call loops, basic "
        "constructor/thunk fast paths, initial RTS dispatch cleanup."
    ),
    "wave-3": (
        "`-XX:-DontCompileHugeMethods` C2 cliff fix, initial primop & "
        "RTS dispatch specialization, first NoFib baseline (`111/118`)."
    ),
    "wave-4": (
        "Direct intra-module calls, `BigNat` fast paths, `ByteArray` "
        "bulk copy/compare intrinsics, `MVar`/`Scheduler` contention "
        "reduction (`112/118` NoFib)."
    ),
    "wave-5": (
        "`-O2` closure optimization, 44 `BigNat` intrinsics, thread "
        "census & exception unwind fast paths (`114/118` NoFib)."
    ),
    "wave-6": (
        "Flat-capture `Thunk` factories, `BigNat`/`Show` fast paths, "
        "FFI & `STM` contention improvements on silent host `darwin-3`."
    ),
    "wave-7": (
        "Boot-archive refresh, specialized `Con1`/`Con2` constructors, "
        "`STM`/`MVar` wakeup fast paths, `ByteArray`/`Addr` bulk primitives."
    ),
    "wave-8": (
        "$O(1)$ `ThrowToWaitIndex`, unboxed `Integer` (`IS`/`NS`) fast "
        "paths, proven-WHNF skip analysis, FFI `DowncallPlan` caching."
    ),
    "wave-9": (
        "Pure-limb `BigNat` arithmetic, `List`/`ThreadId` intrinsics, "
        "inline join/case regions, `PAP`/stack drain fast paths, "
        "packaged `fastRuntime` default."
    ),
    "wave-10": (
        "Capability owner-inbox ingress, 511-rep canonical `PAP`/`Apply`, "
        "Knuth-D `BigNat` division & $10^{19}$ `Show`, hoisted "
        "`PAP`/`Addr` scalarization, single-downcall FFI, inline `MVar`."
    ),
    "wave-11": (
        "Scalar `b<N>$direct` entrypoints, `tableswitch`/`lookupswitch` "
        "`case`, single-cast `readFields`, `Base` `Int` intrinsics, "
        "zero-box `BigNatOps` + Stein binary GCD + D&C `show`, FFM "
        "`critical(false)` + arity 0..6 unboxed downcalls, flat-slice "
        "`ContinuationCapture`, flat 1-2 capture `Pap`/`Apply`, JDK 25 "
        "`-XX:+UseCompactObjectHeaders`."
    ),
    "wave-12": (
        "JDK 25 GC/JIT matrix (`ParallelGC NewRatio=1`, `ZGC`, GraalVM 25 "
        "PEA), FFM `critical(true)` zero-pin heap `ByteArray` downcalls, "
        "basic-block allocation-charge coalescing & nursery buffering, "
        "hoisted local `fuel` + cold `reserveFailed` outlining + multi-join "
        "state machines + cross-module `Info` direct entries, 16-24B slim "
        "`Con` + `CHARLIKE`/`INTLIKE` tables, Montgomery `BigNat` "
        "`powMod`, thin native C launcher bypassing `Reexec`."
    ),
    "wave-13": (
        "`RtsSwitchPoints` whole-world speculation, `ADR 0022` D2a "
        "lock-free unpinned `ByteArray` (striped-epoch + exact-width "
        "`MemorySegment` lanes), `ADR 0012` §1a/§3a `Loader` "
        "`BootstrapMethods` sandboxing + `invokedynamic` `ApplyBootstrap` "
        "PIC with bound `$direct` handles + 16-24B slim `Addr` & 2-lane "
        "`(owner, offset)` `Addr#` ABI, zero-alloc `Apply` saturation."
    ),
    "wave-14": (
        "`ADR 0013` 24-32B sealed flat-capture `Thunk` + single-word "
        "multiplexed `stateOrPayload` `VarHandle` CAS + "
        "`SP_SINGLE_CAPABILITY`, `GOAL-0023` `Capability`-local 256-slot "
        "scratch registers + unmounted `Fiber` parked handoff slots, "
        "`SP_NO_PROMPTS` shadow-slot lazy frame materialization + "
        "`$pure` unboxed leaf workers."
    ),
    "wave-15": (
        "Runtime `defineHiddenClass` `Pap`/dictionary specialization "
        "(`PapSpecializer`), Ennals–Peyton Jones optimistic evaluation "
        "(`SpeculationProfiler`), CoW $O(1)$ prompt-segmented one-shot "
        "stacks, lazy cold-shard loading + JDK 25 Project Leyden "
        "`-XX:AOTCache` + Valhalla `value class` carrier probe + GraalVM "
        "Truffle Bytecode-DSL guest engine prototype."
    ),
    "wave-16": (
        "Compiler+RTS SHA-stamped `boot-archive.jar` refresh, `Con.boxInt` "
        "C2 escape-analysis restoration, `ADR 0005` Mach-O/ELF binary-verified "
        "`critical(false)` leaf FFI + `FfiDowncallBootstrap`, `PapSpecializer` "
        "`BSM_CLASS_DATA` `$direct` dispatch + `CombinatorSpecializer` "
        "step-cloning, `ADR 0022` D2b zero-fence `ByteArray` + 2-object lazy "
        "`Pin` + SWAR `elemIndex`, inline `IS` `BigNat`/`Ratio` intrinsics, "
        "depth-bounded `$pureRec` recursive workers + 64-bit ALU/bitops, "
        "16-stripe $O(1)$ intrusive `Weak` registry."
    ),
    "wave-17": (
        "`ADR 0001`/`0010`/`0012` §1c `jstg-2.3` scalar optimization facts + "
        "cross-JAR `invokedynamic` `ImportBootstrap` `$direct` "
        "`ConstantCallSite` dispatch & WHNF `Enter` elision, intra-function "
        "`RegionEscapeLowering` constructor virtualization, multi-function "
        "`SccSupermethodLowering` `tableswitch` loops, range-unwind "
        "`CatchFrame` skipping + lock-free uncontended `MVar` CAS + pooled "
        "inline-scan `StmTxn`."
    ),
    "wave-18": (
        "Owner-preserving `MemchrIntrinsic` (`MallocOps.memchrOffset`, zero "
        "pinning/FFI) + selective frontend `--frontend-cotune` (`-fdicts-strict "
        "-fspec-constr -flate-dmd-anal`), `native-hs` fast-path parity "
        "(`ApplyBootstrap`/`ImportBootstrap`, `$direct`, `$pure`, Tier-1 "
        "`OptimisticEval`) + `ghcd` `.jstg`->`.jar` cache + Stage-2 `--worker`, "
        "opt-in GraalVM Truffle PE `eff/*` tier & Valhalla `ValueMultiReturn`."
    ),
    "wave-19": (
        "Native JVM `double`/`float` register lanes (`dload`/`fload`) + `$pure` "
        "FP admission + `NativeMath` `critical(false)` + Hacker's Delight "
        "magic-multiply constant `div`/`mod`, fused `unpackCString#`/"
        "`unpackCStringUtf8#` intrinsics + ASCII `Char` tables + zero-alloc "
        "`MutVar.modify2` + 64KB buffered-FD stdout, zero-byte inline "
        "`Con.tag` in 4B slack + single-acquire `Thunk` WHNF peek, "
        "`SP_SINGLE_FIBER_UNBOUNDED` fuel/alloc elision + `<325B` `$direct` "
        "outlining + `Dispatcher` `pollFlags`, default Leyden `-XX:AOTCache`."
    ),
    "wave-20": (
        "Zero-volatile `ByteArray` `long[] words` scalar fast path + `BigNatOps` "
        "direct limbs & Toom-3, `invokedynamic` `FfiDowncallBootstrap` + inline "
        "`checkPostCall` + small `memcmp`/`memcpy` intrinsics, lock-free single-"
        "carrier `Thunk.publish` + guarded `quot`/`rem` `OptimisticEval`, "
        "`ISSpec` bitwise/mod & ASCII `show` consumer fusion, unpoisoned `$pure`/"
        "`$pureRec` 64-bit/narrow/carry/quot ops, hoisted `NativeSegment` loop "
        "validation, cached `ALLOW_USER_FFI` + `Info.isUnwindSpecial` + `Pap` "
        "chain coalescing."
    ),
    "wave-21": (
        "Flat `Con.W1R3`/`W1R4`/`W3`/`W4` shapes + zero-reclone `ConN` + escape-"
        "aware `boxCharW1`/`boxIntW1` + depth-1 `allowInlineCase`, SHA-256 "
        "content-addressed macOS AMFI native-asset cache + prefix-filtered "
        "`Main.readJar`, single-waiter `MVar` handoff + epoch-cached "
        "`listThreads#` + prefix `StmTxn.reset` + direct `byte[]` `VarHandle` "
        "atomics, pooled upcall `Fiber` + un-vararged FFI adapters + frozen "
        "`HsArray` plain loads, loop-invariant `$pureRec` ref specialization + "
        "binary-call guard amortization + `ComprehensionSumLowering`."
    ),
    "wave-22": (
        "`boot-archive` re-exported with `--frontend-cotune`, promoted "
        "`boundedDirectTail` (`ISO-02a`) + `singleEntryThunk` & `selectorThunk` "
        "(`ISO-03`) + Leyden `BigNat` warmup (`W22A`), plus post-`Loader.check` "
        "`java.lang.classfile` `condy` constant folding of `cons[]`/`infos[]`/"
        "`statics[]` & cross-module static worker devirtualization (`W22B`)."
    ),
    "wave-22-gate": (
        "4-kernel falsification check of the `$jvmDirect` / lambda-lift / "
        "`State#`-array lowering thesis on `nqueens:default`, `rb-tree-map`, "
        "`tail-sum:int64`, and `bytearray-compare-copy:eq` (pass: `< 3.0x` "
        "native with full differential, `StackCheck`, `AsyncCheck`, and "
        "`WeakCheck` conformance) before the full Wave 22 rollout."
    ),
    "wave-22a": (
        "Step-0 harvest: JSTG `2.3-draft` `OptFacts` emission in `Export.hs` + "
        "`boot-archive` re-export with `--frontend-cotune`, promoted "
        "`boundedDirectTail` (`ISO-02a`) + `singleEntryThunk` & `selectorThunk` "
        "(`ISO-03`) + Leyden `BigNat` warmup, after the `Wave 22C` "
        "pre-benchmark trap fixes (`ISO-04..10`)."
    ),
    "wave-22b": (
        "Big lever 1: `-XX:AOTCache`-clean compile-time `invokestatic "
        "TargetModule.b<N>$sdirect` cross-module linking (`13,037` static "
        "methods across `191/207` `boot-archive` classes), `LinkerCondyBootstrap` "
        "for settled link-time descriptors, and `MutableCallSite` `CafBootstrap` "
        "for retryable CAFs (`INV-RTS-003`)."
    ),
    "wave-22c": (
        "Forensic A/B harness hardening: fail closed on unilaterally "
        "crashed/dropped cells, paired `JVM ms` deltas alongside ratio deltas "
        "with `>2%` native-denominator drift flagging, shared-native baseline "
        "reuse, and `git` / `-Dghcjvm.*` / `native_ghc_flags` / boot-archive "
        "provenance stamping."
    ),
    "wave-23": (
        "Dedicated static `$unboxed` sibling worker ABI via 15 pure-`<init>` "
        "scalar-replaced `UnboxedRet` carriers + multi-result unboxed-tuple "
        "`(# a, b #)` admission into `$pure`, `$pureRec`, and `$jvmDirect` "
        "without polymorphic `Code.run` return bloat or `Capability` scratch."
    ),
    "wave-24": (
        "Integrated Wave 22B (`$sdirect` + `CafBootstrap`) + Wave 23 "
        "(`$unboxed` pure-`<init>` `UnboxedRet` carriers) + Wave 24 "
        "(`$jvmDirect` `MAX_JVM_DIRECT_DEPTH=64` structured ADT/lambda-lifted "
        "recursion) + runtime `SP_SINGLE_FIBER_UNBOUNDED` activation "
        "(`Scheduler.attachTimers` + `quantumSlowPath`)."
    ),
    "wave-21-5": (
        "True `static final MutableCallSite` guards in `RtsSwitchPoints` "
        "(0 `ldar`s), `ByteArray.unpinnedAtBirth`, wired Wave-20 `Codegen` "
        "loop/show/IS-loop hooks, and `2^k` / small-vs-wide `BigNatOps.integerMod`."
    ),
    "wave-25": (
        "Default `-O1`/`-O2` frontend co-tuning + `-funbox-small-strict-fields` "
        "(including `boot-archive` re-export) + wide flat sealed `Con` shapes "
        "(`W3R1`, `R5..R8`) + peephole-clean `double`/`float` constructor lanes."
    ),
    "wave-26": (
        "LSE-safe `Thunk` fast path + flat `Pap` (`ISO-05`) + `Con.TmcR2` `TMC` "
        "(`ISO-06`) + `Double`/nested stream deforestation (`W26A`), plus "
        "1-2 limb `BigNat` `div`/`mod` + `<200B` `ColdArmOutlining` (`W26B`)."
    ),
    "wave-26a": (
        "L2/L5-safe `Thunk` fast path + flat `Pap` (`ISO-05` with `tableswitch "
        "(pap.shapeTag)`) + `Con.TmcR2` Tail-Modulo-Cons (`ISO-06`) + "
        "generalized `Double`/nested stream deforestation."
    ),
    "wave-26b": (
        "Allocation-free 1-2 limb `BigNat` `div`/`mod`/`quot`/`rem` + "
        "`Rational` (`:%`), `<200B` `ColdArmOutlining` curing the GraalVM "
        "huge-method compile cliff, and NoFib `--warmup-forks`."
    ),
    "wave-27": (
        "Pure `Con`/`Pap` `<init>` constructors unlocking C2 escape analysis & "
        "Graal PEA scalar replacement, basic-block coalesced `Fiber` alloc-"
        "limit charges, compact 8B object headers + Generational ZGC."
    ),
    "wave-28": (
        "Typed virtual `Closure`/`Pap` `applyW`/`applyR`/`applyWW`/`applyRR` "
        "fast-apply entrypoints invoking `$jvmDirect` in registers with C2 "
        "bimorphic receiver inline caching across higher-order boundaries."
    ),
    "wave-28a": (
        "Post-merge reconciliation of in-flight Waves 22-28 (`Thunk` L2/L5 "
        "safety, pure-`<init>` `Ret*` carriers, `TypeProfileWidth=2` audit, "
        "and `<200B` hot fast-path bytecode caps)."
    ),
    "wave-28b": (
        "Principled `opt :: MSTG -> MSTG` (`JstgOpt` `Doc -> Doc`) optimizer "
        "pipeline, lossless `Writer.java` round-trip, `JstgVerify` pre/post "
        "linter, `LambdaLiftPass` + `PeepholeLicmPass`, and 4-rule migration gate."
    ),
    "wave-28c": (
        "`CountedArrayLoopPass` (`opt :: MSTG -> MSTG`) bulk/SWAR 64-bit word-"
        "lane lowering for `ByteArray#` & `Addr#` fill/checksum/copy/compare loops."
    ),
    "wave-28d": (
        "Wave 28A guardrails + Wave 28B `opt :: MSTG -> MSTG` (`JstgOpt` "
        "`Doc -> Doc`, `LambdaLiftPass` `+600` boot workers, `PeepholeLicmPass`) "
        "+ Wave 28D `StreamFoldFusionPass` + W25 full-backend co-tuning."
    ),
    "wave-28e": (
        "`CharBuilderSinkPass` (`opt :: MSTG -> MSTG`) chunked `[Char]`/`String` "
        "builder sink & `unpackAppendCString#` fusion."
    ),
    "wave-28f": (
        "Calibrated `>=32`-limb `BigNatOps` crossover to C2/Graal-intrinsified "
        "`java.math.BigInteger` (`_multiplyToLen`/`_montgomeryMultiply`) + D&C `show`."
    ),
    "wave-29": (
        "`PeepholeLicmPass` (`opt :: MSTG -> MSTG`) loop-header `CaseE` hoisting "
        "+ depth-3 `CaseE` spine 1-iteration loop unswitching (cascading into "
        "`LambdaLiftPass`), plus zero-lookup `flatPap`, fused `catch#`/mask/`raiseUser` "
        "fast paths, narrow FFI leaf adaptation, and `IS` `div`/`quot` fast paths."
    ),
    "wave-30": (
        "Hadrian `-O2` cross-module unfoldings (`-fexpose-all-unfoldings "
        "-fspecialise-aggressively`), `PeepholeLicmPass` `LetE`-spine unswitch + "
        "`LambdaLiftPass` local-fn lift, flat `Pap.of*` + `$direct` local lambdas, "
        "PIC `Thunk->Pap` unwrap + flat `SingleEntry`, inline `Abi.RETURN` "
        "`catch#`/`mask*#`/`keepAlive#`/`atomically#`/`catchRetry#` + `MVar.tryPutDirect`, "
        "`$unboxed` `st+1` fix (`real/anna` `114/118`), and W32A `Thunk.forceDirect` + "
        "Tier-2 `$w*` `OptimisticEval`."
    ),
    "wave-31": (
        "Wave 28F `>=32`-limb `BigNatOps` `BigInteger` crossover + base-`10^19` "
        "`show-fold` fusion + `$w$spowImpl1` `pow2` intrinsic + `MAX_JVM_DIRECT_DEPTH=256`, "
        "plus Wave 31 `1024`-step SIMD strip-mined `$pureRec` loops (`tail-sum:int64` `0.13x`), "
        "runtime higher-order `Pap` devirtualization, and `SimdVectorOps`."
    ),
    "wave-32": (
        "Wave 28E `CharBuilderSinkPass` (`json-parse-render` `-40.3%`, `1.70s`) + "
        "Wave 28G counted `BS.pack` deforestation & `$jvmDirect` `Addr#`/`touch#` "
        "(`bytestring-builder-binary` `-62.0%`) + Wave 29F inline `StmTxn`/`TVar`, "
        "`WaitEdge` CAS & `MVar` fast paths + Wave 32B..D fault-reverting "
        "`OptimisticEval` speculative thunk elision (`thread-enumerate` `-46.0%`, "
        "`tail-sum:integer-tail` `0.10x`, 10 cells `<1.0x`)."
    ),
    "wave-33": (
        "Wave 28F/29G 32-step foreign join tiles (`unsafe-downcall` `-67.6%`, "
        "`foreignptr-finalize` `-61.5%`), 2-chunk show tile (`bignum:show` `-33.5%`), "
        "& `$jvmDirect` `ThreadId#` + Wave 33A/33B `Thunk.enterForCaseReturn`, "
        "wide-loop `$direct` admission (`word-bitops:wrapper` `-83.4%` to `0.85x`), "
        "local-thunk `smallFrame`, indy void apply & compact flat-`Pap` PIC "
        "(`opaque-pap` `-49.2%`, `fusion` `-48.7%` to `1.05x`, 11 cells `<1.0x`)."
    ),
    "wave-33c": (
        "Wave 28G Stage-2C `writeWord8OffAddr#` pack loop & `bytestring-pack-eq-sink` "
        "(`bytestring-builder-binary` `-53.4%` to `2.40x`) + Wave 28E/28F Stage-2A/2B "
        "strict-suffix `$wspan`, finite-acc `reverse`, `$jvmDirect` `reallyUnsafePtrEquality#`, "
        "& `BigNatOps` `DEC_PAIRS` (`bignum:show` `-5.1%` to `9.04x`) + Wave 33C array-free "
        "wide updating `Thunk` envs & direct oversaturated `[VOID]` calls "
        "(`higher-order-pap:fusion` `-22.2%` to `0.82x`, 12 cells `<1.0x`, Graal warm `2.46x`)."
    ),
    "wave-33d": (
        "Wave 28E Stage-3A/3B `ListOps.appendEvaluated`/`wspanEvaluated` & call-site strict "
        "`either-pair-span-strict` (`json-parse-render` `-40.1%` to `2.78x` / `0.897s`, Wave 28E "
        "`<1.3s` target met!) + Wave 28G Stage-3C counted `BS.pack` Builder chunk sink "
        "(`bytestring-builder-binary` `-9.7%` to `2.17x` Temurin / `1.99x` Graal) + Wave 33D "
        "sync-catch range unwind, `ThunkEntry` PIC & 256-deep `$jvmDirect` (`exception:sync` `-4.5%`)."
    ),
    "wave-34a": (
        "Wave 28F Stage-3D..3F counted `Integer` loop runner, worker inlining, & bulk show box "
        "(`bignum:arith` `-77.8%` to `7.93x`, `show` `-27.6%` to `6.54x`, Wave 28F `<8.0x` target met!) "
        "+ Wave 33E stream-thunk drain & guarded `OptimisticEval` (`opaque-pap` `-80.3%` to `1.53x`, "
        "`bytestring-builder` `1.96x`, `json-parse-render` `2.61x` / `0.842s`) + Wave 34A `$jvmDirect` "
        "`(#,#)` multi, inline `let-no-escape` joins, `$w!!`, & sub-270B `BigNatOps` helpers "
        "(`carry-overflow` `-79.9%` to `1.75x`, `integer-divmod` `-69.6%` to `3.11x`; Temurin warm "
        "`1.92x < 2.0x`! Graal warm `2.12x`!)."
    ),
    "wave-34b": (
        "Wave 34B structural-subterm speculative pure-thunk elision in `$jvmDirect` + "
        "`sink-base-case-thunk` & `strict-consumed-map` (`rb-tree-map` `-72.2%` to `2.24x` Temurin / "
        "`-75.2%` to `1.99x` Graal!) + Wave 34C `remInt#` non-zero `modInt# == 0` sign-adjust tower fold "
        "(`thunk-sieve` `-5.9%` to `9.46x`) + Wave 29H 256-deep `Apply` / 640-deep `Thunk` direct budgets, "
        "sub-325B sync unwind, `pushContinuation`, & `Capability.dispatchingFiber` (`exception:async` "
        "`-8.5%`, `atomic-primops-cas` `-8.2%`, `mvar-pingpong` `-7.4%`; Temurin warm `1.80x`! Graal warm "
        "`2.05x` [`18/35 < 2.0x`]!)."
    ),
    "wave-34d": (
        "Wave 34D bounded co-inductive `remInt#` sieve fusion (`thunk-sieve` `-92.8%` to `0.68x` Temurin / "
        "`0.67x` Graal — `1.46x` faster than `ghc -O2`!) + Wave 29I fused `Scheduler.stepCapability` fast "
        "path, lock-free `TimerService` deadline lane, & `OwnerActivity` pool + Wave 33F/33G inline "
        "uncontended `MVar` fast paths, 1-level `mask` wrapper inlining, & nested-`LetE` inner `Pap` "
        "elision (`atomic-primops-cas` `-32.6%` to `3.73x`, `mvar-pingpong` `-20.2%` to `7.08x`, "
        "`exception:cancel-O0` `-9.7%` to `13.89x`, `exception:sync` `-7.2%` to `14.36x`, `thread-ring` "
        "`3.95x < 4.0x`, `integer-divmod` `-8.3%` to `2.67x`; Temurin warm `1.64x` [`18/35 < 2.0x`, "
        "`12/35 < 1.0x`]! Graal warm `1.85x < 2.0x` [`19/35 < 2.0x`, `12/35 < 1.0x`]!)."
    ),
    "wave-34k": (
        "16-wave mega-batch — Wave 34E..34K (interleaved spine amortization, `integerMod 2^k` ring "
        "homomorphism, evaluated-spine `eqString`/`reverse`/`$wunsafeTake`, `$pureRec` compact refill "
        "outlining + `SingleFiberUnbounded` fuel elision, demand-driven `DONE`-fiber semantic "
        "`ThreadCensus` reclamation + `elemThreadId` `Thunk` head unwrap) + Wave 29J..29M (zero-flush "
        "pure upcalls, unboxed FFM upcalls + IO-arity `tryDirectUpcall` + stack-retaining `PooledUpcall`, "
        "special-stack pool + guarded `clearResultBank`, zero-alloc upcall session + inline `Stop` pop) "
        "+ Wave 33H..33N (MVar/STM single-cap fast paths & bailouts, zero-View `IntegerFastOps` + "
        "O(1) `2^64` div/mod, O(1) `ApplyBootstrap` nibble `shapeTag`, zero-explosion 64-bit same-length "
        "`BigNat` divmod): `thread-enumerate` `-84.9%` to `0.65x`, `fib` `-62.1%` to `0.48x`, "
        "`ffi:callback` `-43.4%` to `2.65x`, `tak` `-39.0%` to `1.42x`, `higher-order-pap:fusion` "
        "`-33.6%` to `1.05x`, `rb-tree-map` `-27.6%` to `1.72x`, `bignum:arith` `-23.7%` to `6.30x`, "
        "`integer-divmod` `-21.3%` to `2.10x`, `mvar-pingpong` `-13.1%` to `6.16x`, `bignum:show` "
        "`-12.8%` to `6.24x`; Temurin warm `1.39x` (`-15.2%`, `14/35 < 1.0x`, `21/35 < 2.0x`), cold "
        "`7.99x` (`< 8.0x`!); Graal warm `1.65x` (`-11.2%`, `14/35 < 1.0x`, `20/35 < 2.0x`), cold "
        "`8.25x`; NoFib `114/118` byte-identical on both JVMs!"
    ),
    "wave-29s": (
        "5-wave FFI + concurrency batch — Wave 29N/29O (`MallocOps` precomputed `libcHeapAllocator`, "
        "zero-alloc `rawAddrPrimMh` + live `NativeSegment`-backed `Addr` admission, 64-stripe "
        "`PooledUpcall`/`DeviceErrno` caches, unrolled `Fiber.clearChunk8`) + Wave 29R (`ByteArray` "
        "local `unpinnedAtBirth` fast gates) + Wave 29P v2 (guarded `Scheduler.trace.add`, lock-free "
        "single-cap prologue, zero-RMW `Fiber.markInboxPending`, compact `noteSpecialPushSlow`) + "
        "Wave 29S v2 (192 B outlined `runFastDispatch` + fused single-lock BLOCK/YIELD + "
        "`Fiber.isRootFiber` + O(1) `pendingMigrationCount` + direct same-cap `MVar` wake bypass): "
        "`ffi:callback` `-31.5%` to `1.81x` (`< 2.0x`!), `stm-contended-bank` `-25.7%` to `4.53x`, "
        "`exception:async` `-23.5%` to `11.88x`, `mvar-pingpong` `-22.2%` to `4.79x`, `thread-ring` "
        "`-15.5%` to `3.08x`, `atomic-primops-cas` `-9.0%` to `3.24x`; Temurin warm `1.32x` "
        "(`-4.9%`, `14/35 < 1.0x`, `22/35 < 2.0x`), cold `7.88x` (all-time best); Graal warm "
        "`1.52x` (`-7.8%`, `14/35 < 1.0x`, `22/35 < 2.0x`), cold `8.16x` (all-time best); "
        "NoFib `114/118` byte-identical on both JVMs!"
    ),
    "wave-35d": (
        "9-wave string + exception + concurrency + cold-link batch — Wave 34N/34P (`CharBuilderSinkPass` "
        "static `Con` tail/16-char tile, closed prefix-replace lift, zero-scratch `ListOps.charEscapeSinkEvaluated` "
        "& 2M-cell streaming `replacePrefixEvaluated` suffix sharing: `json-parse-render` `-76.9%` alloc) + "
        "Wave 35A/35A2 (fused `CatchFrame.tryUnwindSyncRaiseAboveZero`, bulk 3-slot `Compiled` pop, tail "
        "identity-mask `stackDepthRefs` elision, lock-free single-cap `throwTo`) + Wave 35B v2 (`BigNat` "
        "counted-loop cache/VH conv/small div, `-N4`-safe `MVar`/`STM` fast paths & direct `postWake`) + "
        "Wave 29Z (zero-`MethodHandle` upcall & `ForeignPtr` touch fast paths) + Wave 35C/35D (`WiredImage` v2 "
        "zero-JSON fast link plan, `boot-digests.bin` v4, split cold boot-preloaded vs warm RTS-only Leyden "
        "`-XX:AOTCache` profiles): `exception:async` `-27.4%` to `8.63x` (`< 10x`!), `json-parse-render` "
        "`-17.5%` to `2.19x` (`705.5ms` Temurin / `2.18x` Graal), `mvar-pingpong` `-13.8%` to `4.13x`, "
        "`stm-contended-bank` `-10.2%` to `4.07x`, `exception:cancel-O0` `-9.8%` to `12.15x`, `thread-ring` "
        "`-6.8%` to `2.87x`, `ffi:callback` `-5.5%` to `1.71x`, `ffi:safe-downcall` `0.26x`; Temurin warm "
        "`1.31x` (all-time best, `14/35 < 1.0x`, `21/35 < 2.0x`), cold `7.43x` (`-5.7%`, all-time best); "
        "Graal warm `1.40x` (`-7.8%`, all-time best, `14/35 < 1.0x`, `22/35 < 2.0x`), cold `7.86x` (`-3.6%`, "
        "first `< 8.0x`!); NoFib `114/118` byte-identical on both JVMs (`6.53x` Temurin / `8.48x` Graal)!"
    ),
    "wave-35h": (
        "Waves 29X/29Y/29Z + 34Q-Fix/34R/34S + `JarMain` single-scan + LLVM Phase B multi-backend ingest — "
        "zero-alloc single-segment `StackClone`, `syncCatch` pre-pass hint, uncontended `MVar` park & parentless "
        "`STM` commit, single-cap `Scheduler.tryDirectWakeLocked` & inline `TimerService.cancel`, `KnownHofSpecializePass` "
        "(with capture-avoiding `hof_inl_` alpha-renaming & self-rec tracking), `BigNat` `W34S`/`W35F` arith/show/divmod "
        "fast paths, `CountedArrayLoopPass` `AffineMod` sign-shift restoration, plus 8-kernel & 12-NoFib LLVM Phase B "
        "Post-TNTC GOT (`0.42x` / `0.50x` geomean): Temurin warm `1.28x` (all-time best, `53.0x` gain from `67.9x` baseline!), "
        "cold `7.25x` (all-time best!); Graal warm `1.44x`, cold `7.67x` (all-time best!); NoFib `114/118` byte-identical on both JVMs!"
    ),
    "wave-35i": (
        "Waves 33D + 34T (v1–v3) + 34U-V2 (`BigNatOps`) — demand-driven cold fast-link & content-addressed `~/.cache` "
        "native-asset vnode reuse, fuse-first `ResultWrappedTmcPass` ordering after `StreamFoldFusionPass` with geometric "
        "`8/32/256` `Con.TmcSlab` & zero-alloc `0/1`-element `Con.R2` fast path, and `BigNatOps` `divmod`/`mod`/`pow2` "
        "fast paths (`higher-order-pap:fusion` `-14.8%` to `1.16x`, `bignum:show` `-11.5%` to `5.93x`, `bignum:arith` "
        "`-5.2%` to `6.49x`, `json-parse-render` `-5.2%` to `2.03x`, `integer-divmod` `-4.8%` to `2.09x`): Temurin warm "
        "`1.27x` (`1.2721x`, all-time best, `53.4x` gain from `67.9x` baseline!), cold `7.03x` (`-3.0%`, all-time best!); "
        "Graal warm `1.50x` (`23/35 < 2.0x`!), cold `7.64x` (all-time best!); NoFib `114/118` byte-identical on both JVMs!"
    ),
}
# Alias: a bare ``wave-1`` (never ingested alone) shares the Wave 1+2 note.
WAVE_OPTIMIZATIONS["wave-1"] = WAVE_OPTIMIZATIONS["wave-2"]
WAVE_OPTIMIZATIONS["wave-0"] = WAVE_OPTIMIZATIONS["baseline"]
WAVE_OPTIMIZATIONS["wave-34"] = WAVE_OPTIMIZATIONS["wave-34k"]
WAVE_OPTIMIZATIONS["wave-35"] = WAVE_OPTIMIZATIONS["wave-35d"]


def wave_summary_for_label(short_label: str, fallback_label: str = "") -> str:
    """Curated summary for a (possibly suffixed) short label.

    ``wave-5b`` resolves via its base ``wave-5``; ``wave-22-gate`` and
    ``wave-22c`` resolve directly; unknown labels fall back to the
    snapshot's own ``label`` (or ``""``).
    """
    if short_label in WAVE_OPTIMIZATIONS:
        return WAVE_OPTIMIZATIONS[short_label]
    m = re.match(r"^(wave-\d+(?:[a-z])?|baseline)-[a-z]+$", short_label)
    if m and m.group(1) in WAVE_OPTIMIZATIONS:
        return WAVE_OPTIMIZATIONS[m.group(1)]
    base = short_label
    m = re.match(r"^(wave-\d+|baseline)[a-z]$", short_label)
    if m:
        base = m.group(1)
    return WAVE_OPTIMIZATIONS.get(base, fallback_label or "")


# Topological wave order: every registered wave short label exactly once,
# in the order waves were (or will be) ingested. ``wave-22-gate`` is the
# 4-kernel falsification precursor; ``wave-22`` keeps the umbrella label
# for already-ingested ``post-wave22`` snapshots; ``wave-22a``/``wave-22b``/
# ``wave-22c`` are the staged Wave 22 rollout.
WAVE_ORDER: list[str] = (
    ["baseline", "wave-1"]
    + [f"wave-{n}" for n in range(2, 22)]
    + ["wave-21-5", "wave-22-gate", "wave-22", "wave-22a", "wave-22b", "wave-22c"]
    + ["wave-23", "wave-24", "wave-25", "wave-26", "wave-26a", "wave-26b", "wave-27", "wave-28"]
    + ["wave-28a", "wave-28b", "wave-28c", "wave-28d", "wave-28e", "wave-28f"]
    + [f"wave-{n}" for n in range(29, 35)]
    + ["wave-34a", "wave-34b", "wave-34d", "wave-34k", "wave-29s", "wave-35", "wave-35d", "wave-35h", "wave-35i"]
)

# Wave registry: short label -> ``{"order": <topological index>}``.
# Snapshots and reports for ``post-wave22-gate``, ``post-wave22c`` and
# friends map through :py:func:`short_wave_label` onto these keys.
WAVE_METADATA: dict[str, dict[str, int]] = {
    wave: {"order": index} for index, wave in enumerate(WAVE_ORDER)
}


# Distinct accessible NoFib wave colors, cool-to-warm in snapshot order.
# The latest wave renders crisp ``#0f766e`` at full opacity / r=4; earlier
# waves render semi-transparent at r=3. Add more entries if >12 NoFib
# waves are ever ingested (the accessor wraps around).
WAVE_NOFIB_COLORS: list[str] = [
    "#94a3b8",
    "#64748b",
    "#818cf8",
    "#60a5fa",
    "#38bdf8",
    "#22d3ee",
    "#2dd4bf",
    "#34d399",
    "#4ade80",
    "#a3e635",
    "#facc15",
    "#fbbf24",
    "#fb923c",
    "#f97316",
    "#f87171",
    "#dc2626",
    "#db2777",
    "#0f766e",
]

NOFIB_CATEGORY_ORDER: list[str] = ["imaginary", "spectral", "shootout", "real"]


def wave_nofib_hue(index: int, total: int) -> float:
    """Hue wheel position for the *index*-th NoFib wave (chronological).

    Rotates evenly around the 360° wheel starting at cool sky-blue
    210.0° over a 330° arc (``210° -> 540°``), so the last wave never
    wraps back onto wave 0's hue. Every wave — including the last —
    gets its own distinct hue.
    """
    span = max(total, 1)
    return (210.0 + (index % span) * (330.0 / max(span, 1))) % 360.0


def _hsl_hex(hue_deg: float, sat: float, light: float) -> str:
    """``#rrggbb`` for an HSL color (hue in degrees, sat/light in 0..1)."""
    red, green, blue = colorsys.hls_to_rgb(
        (hue_deg % 360.0) / 360.0, light, sat)
    return "#{:02x}{:02x}{:02x}".format(
        max(0, min(255, int(round(red * 255)))),
        max(0, min(255, int(round(green * 255)))),
        max(0, min(255, int(round(blue * 255)))),
    )


def wave_nofib_color(index: int, total: int) -> str:
    """Light, airy dot color for the *index*-th NoFib wave (chronological).

    Hue-rotated per wave (including the last — never the dark teal
    override); lightness ``0.68`` keeps the benchmark cloud legible.
    """
    return _hsl_hex(wave_nofib_hue(index, total), sat=0.78, light=0.68)


def wave_nofib_tick_color(index: int, total: int) -> str:
    """Dark, high-contrast geomean-bar color for a NoFib wave.

    Same hue as :func:`wave_nofib_color` but deep dark (lightness
    ``0.28``) so category geomean bars stand out over the dot cloud.
    """
    return _hsl_hex(wave_nofib_hue(index, total), sat=0.88, light=0.28)


# --------------------------------------------------------------------------
# Small numeric helpers
# --------------------------------------------------------------------------

def parse_opt_float(text: str | None) -> float | None:
    """Parse an optional float; ``n/a``/``unresolved``/empty -> None."""
    if text is None:
        return None
    token = text.strip().lower()
    if token in _UNPAIRED_TOKENS:
        return None
    try:
        value = float(token.replace(",", ""))
    except ValueError:
        return None
    if not math.isfinite(value) or value <= 0:
        return None
    return value


def geomean(values: list[float]) -> float:
    """Geometric mean of strictly positive values."""
    if not values:
        raise ValueError("geomean: empty value list")
    total = 0.0
    for value in values:
        if not math.isfinite(value) or value <= 0:
            raise ValueError(f"geomean: nonpositive value {value!r}")
        total += math.log(value)
    return math.exp(total / len(values))


def safe_geomean(values: list[float]) -> float | None:
    """Geometric mean, or None when there is nothing valid to average."""
    positive = [v for v in values if math.isfinite(v) and v > 0]
    if not positive:
        return None
    return geomean(positive)


def quantile(sorted_values: list[float], q: float) -> float | None:
    """Linear-interpolation quantile over an ascending-sorted list."""
    if not sorted_values:
        return None
    if not 0.0 <= q <= 1.0:
        raise ValueError(f"quantile: q out of range: {q!r}")
    if len(sorted_values) == 1:
        return sorted_values[0]
    pos = q * (len(sorted_values) - 1)
    lo = int(math.floor(pos))
    hi = int(math.ceil(pos))
    if lo == hi:
        return sorted_values[lo]
    frac = pos - lo
    return sorted_values[lo] * (1.0 - frac) + sorted_values[hi] * frac


def fmt_ratio(ratio: float | None) -> str:
    if ratio is None:
        return "n/a"
    if ratio >= 100:
        return f"{ratio:.0f}x"
    if ratio >= 10:
        return f"{ratio:.1f}x"
    return f"{ratio:.2f}x"


def fmt_log10(value: float | None) -> str:
    if value is None:
        return "n/a"
    return f"{value:.3f}"


def fmt_ms(ms: float | None) -> str:
    if ms is None:
        return "n/a"
    if ms >= 1000:
        return f"{ms:,.1f}"
    if ms >= 100:
        return f"{ms:.1f}"
    if ms >= 1:
        return f"{ms:.2f}"
    return f"{ms:.3f}"


# --------------------------------------------------------------------------
# Historical Markdown baseline ingestion
# --------------------------------------------------------------------------

_TABLE_ROW_RE = re.compile(
    r"^\|\s*(?P<cell>[^|]+?)\s*"
    r"\|\s*(?P<native>[^|]+?)\s*"
    r"\|\s*(?P<jvm>[^|]+?)\s*"
    r"\|\s*(?P<ratio>[^|]+?)\s*"
    r"\|\s*(?P<class>[^|]+?)\s*\|$"
)
_LEADING_FLOAT_RE = re.compile(r"^([0-9]+(?:\.[0-9]+)?)")


def _parse_md_ratio_token(token: str) -> float | None:
    token = token.strip().lower()
    if token in _UNPAIRED_TOKENS:
        return None
    match = _LEADING_FLOAT_RE.match(token)
    if not match:
        return None
    return parse_opt_float(match.group(1))


def parse_baseline_md(path: str | Path) -> dict[str, dict[str, dict[str, float]]]:
    """Parse warm + cold paired cells from the historical baseline Markdown.

    Returns ``{"warm": {cell_id: {...}}, "cold": {...}}`` with
    ``native_ms``, ``jvm_ms`` and ``ratio`` floats. Unpaired rows
    (``n/a`` cells) are skipped.
    """
    text = Path(path).read_text(encoding="utf-8")
    modes: dict[str, dict[str, dict[str, float]]] = {"warm": {}, "cold": {}}
    current: str | None = None
    for line in text.splitlines():
        stripped = line.strip()
        if stripped.startswith("## Warm mode"):
            current = "warm"
            continue
        if stripped.startswith("## Cold mode"):
            current = "cold"
            continue
        if stripped.startswith("## ") and (
            "Warm mode" not in stripped and "Cold mode" not in stripped
        ):
            if current is not None and (
                stripped.startswith("## Compile")
                or stripped.startswith("## Honest")
            ):
                current = None
            continue
        if current is None or not stripped.startswith("|"):
            continue
        match = _TABLE_ROW_RE.match(stripped)
        if not match:
            continue
        cell = match.group("cell").strip()
        if cell == "cell" or set(cell) <= {"-", " "}:
            continue
        if _is_bad_classification(match.group("class")):
            continue
        native_ms = parse_opt_float(match.group("native"))
        jvm_ms = parse_opt_float(match.group("jvm"))
        ratio = _parse_md_ratio_token(match.group("ratio"))
        if native_ms is None or jvm_ms is None or ratio is None:
            continue
        modes[current][cell] = {
            "native_ms": native_ms,
            "jvm_ms": jvm_ms,
            "ratio": ratio,
        }
    return modes


# --------------------------------------------------------------------------
# Bench campaign JSON ingestion (scripts/run_native_vs_jvm_bench.py)
# --------------------------------------------------------------------------

def load_bench_cells(path: str | Path) -> list[dict]:
    """Load campaign cells from a ``summary.json`` (or bare cell list)."""
    raw = json.loads(Path(path).read_text(encoding="utf-8"))
    if isinstance(raw, dict):
        if "cells" not in raw or not isinstance(raw["cells"], list):
            raise ValueError(
                f"perf_dashboard: {path}: missing required field 'cells' "
                "(expected run_native_vs_jvm_bench.py summary.json)"
            )
        cells = raw["cells"]
    elif isinstance(raw, list):
        cells = raw
    else:
        raise ValueError(
            f"perf_dashboard: {path}: expected a summary object or cell list"
        )
    for entry in cells:
        if not isinstance(entry, dict):
            raise ValueError(
                f"perf_dashboard: {path}: cell entry is not an object: {entry!r}"
            )
    return cells


def load_bench_cells_and_raw(
    path: str | Path,
) -> tuple[list[dict], object]:
    """Load campaign cells plus the raw parsed payload in ONE read.

    ``load_bench_cells`` plus a second ``json.loads(read_text)`` for the
    raw payload (provenance gating) reads and parses every campaign file
    twice. This helper performs the single read/parse and returns both
    ``(cells, raw)`` with byte-identical validation semantics: the same
    ``ValueError`` messages fire for the same malformed inputs.
    """
    raw = json.loads(Path(path).read_text(encoding="utf-8"))
    if isinstance(raw, dict):
        if "cells" not in raw or not isinstance(raw["cells"], list):
            raise ValueError(
                f"perf_dashboard: {path}: missing required field 'cells' "
                "(expected run_native_vs_jvm_bench.py summary.json)"
            )
        cells = raw["cells"]
    elif isinstance(raw, list):
        cells = raw
    else:
        raise ValueError(
            f"perf_dashboard: {path}: expected a summary object or cell list"
        )
    for entry in cells:
        if not isinstance(entry, dict):
            raise ValueError(
                f"perf_dashboard: {path}: cell entry is not an object: {entry!r}"
            )
    return cells, raw


def _bench_cell_parts(entry: dict) -> tuple[str, str] | None:
    """Return (cell_id, mode_kind) or None when the entry is unusable."""
    benchmark = entry.get("benchmark")
    variant = entry.get("variant")
    if not benchmark or not variant:
        return None
    mode = str(entry.get("mode", ""))
    if mode.startswith("warm"):
        kind = "warm"
    elif mode.startswith("cold"):
        kind = "cold"
    else:
        return None
    return (f"{benchmark}:{variant}", kind)


def _finite_cell_number(value: object) -> float | None:
    """Finite numeric cell value as float, else None (bools excluded)."""
    if isinstance(value, bool):
        return None
    if isinstance(value, (int, float)) and math.isfinite(value):
        return float(value)
    return None


# Note [Cold-E2E Page-Cache & Geomean Consistency]
# ------------------------------------------------
# Companion to the same-named Note in
# ``scripts/run_native_vs_jvm_bench.py``. The per-cell ``ratio`` is the
# geometric mean of paired per-fork ratios, so the milliseconds shown
# beside it must be geometric means too: ``jvm_ms / native_ms`` must
# reproduce ``cold_ratio`` (exactly when every fork pairs; within
# pairing noise otherwise). Reporting arithmetic-mean millis beside
# that ratio silently mixes AM with GM: the unprimed fork-0
# page-cache spike (W43 ``fib:default`` fork #0: 578 ms vs ~37 ms
# steady) inflates the AM (83.38 ms) far above the GM (48.09 ms), so a
# displayed ``601.78 / 83.38 = 7.22x`` contradicts the recorded
# ``12.51x`` by ~1.7x (W40: ~1.75x). Cold cells therefore read
# ``native_geomean_ns`` / ``jvm_geomean_ns`` (falling back to the AM
# means only for legacy payloads that predate per-fork recording).
# Warm cells keep AM millis: warm forks are per-fork means of
# in-process iterations with no fresh-process page spike, so AM ~= GM
# there and longitudinal warm history is untouched.
def _finite_pos_ns(value: object) -> float | None:
    """Finite positive nanosecond gauge as float, else None."""
    if isinstance(value, bool):
        return None
    if (
        isinstance(value, (int, float))
        and math.isfinite(value)
        and value > 0
    ):
        return float(value)
    return None


def _merge_cell_noise(src: dict, dst: dict) -> None:
    """Aggregate host-noise telemetry across warm + cold entries.

    ``max_loadavg_1m`` takes ``max(...)`` (ignoring missing/non-finite)
    and ``noisy_host`` takes boolean ``or``, so a noisy cold fork is
    never masked by a quiet warm fork (or vice versa).
    """
    load = _finite_cell_number(src.get("max_loadavg_1m"))
    if load is not None:
        prev = _finite_cell_number(dst.get("max_loadavg_1m"))
        dst["max_loadavg_1m"] = load if prev is None else max(prev, load)
    if isinstance(src.get("noisy_host"), bool):
        dst["noisy_host"] = bool(dst.get("noisy_host", False)) or bool(
            src["noisy_host"]
        )


def _nonnegative_count(value: object) -> int | float | None:
    """Non-negative finite counter value as a number, else None."""
    if isinstance(value, bool):
        return None
    if isinstance(value, int) and value >= 0:
        return value
    if isinstance(value, float) and math.isfinite(value) and value >= 0:
        return value
    return None


def _merge_sidecar_cell(src: dict, dst: dict, *, overwrite: bool) -> None:
    """Carry BenchLauncher sidecar telemetry into a merged cell entry.

    Preserves ``alloc_bytes`` (``carrier_alloc_delta_bytes`` preferred,
    ``alloc_bytes`` fallback), ``spec_attempts`` / ``spec_successes`` /
    ``spec_aborts`` counters, and the ``sp_single_fiber_unbounded``
    boolean. Warm entries win over cold ones (``overwrite=True`` for
    warm), so the merged value is deterministic regardless of input
    order; cold only fills keys warm never set.
    """
    alloc = _finite_cell_number(src.get("carrier_alloc_delta_bytes"))
    if alloc is None:
        alloc = _finite_cell_number(src.get("alloc_bytes"))
    if alloc is not None and (overwrite or "alloc_bytes" not in dst):
        dst["alloc_bytes"] = alloc
    for key in ("spec_attempts", "spec_successes", "spec_aborts"):
        count = _nonnegative_count(src.get(key))
        if count is not None and (overwrite or key not in dst):
            dst[key] = count
    flag = src.get("sp_single_fiber_unbounded")
    if isinstance(flag, bool) and (overwrite or "sp_single_fiber_unbounded" not in dst):
        dst["sp_single_fiber_unbounded"] = flag


def bench_cells_to_map(
    cells: list[dict], runtime: str = "temurin"
) -> dict[str, dict[str, float]]:
    """Reduce campaign cells to ``{cell_id: {native_ms, jvm_ms, ratio}}``.

    Only paired cells qualify: ``blocks >= 2`` with a strictly positive
    reported ratio and strictly positive means. ``unresolved`` /
    oracle-failed cells are skipped silently (never averaged in).

    Confidence bounds stay mode-specific (``warm_ci_lo/hi`` vs
    ``cold_ci_lo/hi``); legacy ``ci_lo``/``ci_hi`` track the warm CI when
    warm is present and are set from cold only as a cold-only fallback,
    never overwritten by cold. Host-noise telemetry aggregates across
    modes (``max`` load, ``or`` noise).
    """
    out: dict[str, dict[str, float]] = {}
    for entry in cells:
        if is_compile_receipt(entry):
            # See Note [Tier-4 Compile vs Cold-E2E Split]: compiler
            # self-performance never enters runtime maps, even when the
            # receipt carries runtime-shaped fields.
            continue
        if entry.get("runtime") != runtime:
            continue
        parts = _bench_cell_parts(entry)
        if parts is None:
            continue
        cell_id, kind = parts
        if _is_bad_classification(entry.get("classification")):
            continue
        try:
            blocks = int(entry.get("blocks", 0) or 0)
        except (TypeError, ValueError):
            continue
        if blocks < 2:
            continue
        ratio = entry.get("ratio")
        if not isinstance(ratio, (int, float)) or not math.isfinite(ratio):
            continue
        if ratio <= 0:
            continue
        if kind == "cold":
            # See Note [Cold-E2E Page-Cache & Geomean Consistency]:
            # cold_ratio is a GM of paired per-fork ratios, so cold
            # millis must be geometric means (AM means would
            # reintroduce the fork-0 page-cache spike the ratio
            # excludes). Legacy payloads without geomean fields fall
            # back to the AM means.
            native_ns = _finite_pos_ns(
                entry.get("native_geomean_ns"))
            if native_ns is None:
                native_ns = _finite_pos_ns(
                    entry.get("native_mean_ns"))
            jvm_ns = _finite_pos_ns(entry.get("jvm_geomean_ns"))
            if jvm_ns is None:
                jvm_ns = _finite_pos_ns(entry.get("jvm_mean_ns"))
            if native_ns is None or jvm_ns is None:
                continue
            native_ms = native_ns / 1e6
            jvm_ms = jvm_ns / 1e6
        else:
            try:
                native_ms = float(entry["native_mean_ns"]) / 1e6
                jvm_ms = float(entry["jvm_mean_ns"]) / 1e6
            except (KeyError, TypeError, ValueError):
                continue
            if not (
                math.isfinite(native_ms)
                and math.isfinite(jvm_ms)
                and native_ms > 0
                and jvm_ms > 0
            ):
                continue
        if kind == "warm" and native_ms < 0.001 and (
            entry.get("native_reused_from")
            or cell_id == "bignum-arith-show:sentinel-t22671"
        ):
            # Sub-tick warm native timer degeneracy (e.g. 44 ns
            # sentinel-t22671 noise under --reuse-native-from): the
            # native timer never resolved this cell, so it stays
            # unresolved and can never enter longitudinal warm geomeans.
            continue
        key = "native_ms" if kind == "warm" else "native_cold_ms"
        out.setdefault(cell_id, {})[key] = native_ms
        out[cell_id]["jvm_ms" if kind == "warm" else "jvm_cold_ms"] = (
            jvm_ms if kind == "warm" else jvm_ms
        )
        if kind == "warm":
            mode_ci = (("ci_lo", "warm_ci_lo"), ("ci_hi", "warm_ci_hi"))
        else:
            mode_ci = (("ci_lo", "cold_ci_lo"), ("ci_hi", "cold_ci_hi"))
        if kind == "warm":
            out[cell_id]["ratio"] = float(ratio)
            for legacy_key, mode_key in mode_ci:
                bound = _finite_cell_number(entry.get(legacy_key))
                if bound is not None:
                    out[cell_id][legacy_key] = bound
                    out[cell_id][mode_key] = bound
        else:
            out[cell_id]["cold_ratio"] = float(ratio)
            for legacy_key, mode_key in mode_ci:
                bound = _finite_cell_number(entry.get(legacy_key))
                if bound is not None:
                    out[cell_id][mode_key] = bound
                    if legacy_key not in out[cell_id]:
                        out[cell_id][legacy_key] = bound
        _merge_cell_noise(entry, out[cell_id])
        _merge_sidecar_cell(entry, out[cell_id], overwrite=(kind == "warm"))
    return out


def bench_failed_cell_ids(
    cells: list[dict], runtime: str = "temurin"
) -> dict[str, set[str]]:
    """Cell ids present in ``cells`` but rejected for each mode.

    Returns ``{"warm": {...}, "cold": {...}}`` with the ``benchmark:variant``
    ids that appeared in the incoming campaign JSON for ``warm-jit`` /
    ``cold-e2e`` but carry no usable measurement (bad ``classification``,
    ``<2`` blocks, missing/non-positive ratio or means). Callers use this to
    clear stale passing measurements when re-ingesting into an existing
    snapshot id instead of retaining them.
    """
    failed: dict[str, set[str]] = {"warm": set(), "cold": set()}
    accepted = bench_cells_to_map(cells, runtime=runtime)
    for entry in cells:
        if is_compile_receipt(entry):
            # Compile receipts are not runtime failures (see Note
            # [Tier-4 Compile vs Cold-E2E Split]).
            continue
        if entry.get("runtime") != runtime:
            continue
        parts = _bench_cell_parts(entry)
        if parts is None:
            continue
        cell_id, kind = parts
        present = (
            ("ratio" in accepted.get(cell_id, {}))
            if kind == "warm"
            else ("cold_ratio" in accepted.get(cell_id, {}))
        )
        if not present:
            failed[kind].add(cell_id)
    return failed


# --------------------------------------------------------------------------
# Tier-4 compile vs cold-e2e split
# --------------------------------------------------------------------------
#
# Note [Tier-4 Compile vs Cold-E2E Split]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``run_native_vs_jvm_bench.py`` emits two fundamentally different
# Tier-4 telemetry kinds that must never be conflated (INV-TEST-002):
#
# * ``type == "compile"`` receipts (``--compile`` campaigns) time the
#   *compiler itself* (``compile_cell`` ``wall_ns`` per compiler/scope).
#   These are compiler self-performance.
# * runtime campaign cells (``mode == "cold-e2e"``) execute the already
#   built tiny Tier-4 binaries (``compile-module-graph``,
#   ``self-compile-hello``) as fresh single-shot processes. Their
#   ``~22.7x`` ratios measure binary *startup*, never compilation.
#
# A ``type == "compile"`` receipt is therefore refused by every runtime
# map below (even when it carries runtime-shaped fields), and Tier-4
# runtime rows are always labeled with their actual ``cold-e2e``
# runtime mode. Snapshots without compile telemetry carry an honest
# ``UNRUN`` compile summary instead of falling back to cold-e2e
# startup ratios. Classification is driven purely by the receipt
# ``type``/``mode`` fields, never by benchmark-name fast paths
# (INV-QUAL-006).
# --------------------------------------------------------------------------

#: Receipt ``type`` value marking compiler self-performance telemetry
#: (``run_native_vs_jvm_bench.py --compile`` ``compile_cell`` records).
COMPILE_RECEIPT_TYPE = "compile"

#: Compile summary status when no ``type == "compile"`` telemetry has
#: been ingested for the snapshot (never a cold-e2e fallback ratio).
COMPILE_STATUS_UNRUN = "UNRUN"

#: Compile summary status when compile telemetry is recorded.
COMPILE_STATUS_RECORDED = "recorded"

#: Cell-id prefixes of the Tier-4 single-shot runtime programs. These
#: execute as ``cold-e2e`` binary startup measurements by design (see
#: Note [Tier-4 Cold-Only Single-Shot Cells] in
#: ``run_native_vs_jvm_bench.py``); the prefixes only drive honest
#: display labeling, never ratio math.
TIER4_RUNTIME_CELL_PREFIXES: tuple[str, ...] = (
    "compile-module-graph:",
    "self-compile-hello:",
)


def receipt_kind(entry: object) -> str:
    """Telemetry kind of one campaign record: ``"compile"`` or ``"runtime"``.

    Pure: only the receipt ``type`` field decides. ``type == "compile"``
    marks compiler self-performance (``--compile``); anything else
    (absent, blank, or any other value) is runtime execution telemetry.
    """
    if isinstance(entry, dict):
        raw = entry.get("type")
        if isinstance(raw, str) and raw.strip().lower() == COMPILE_RECEIPT_TYPE:
            return "compile"
    return "runtime"


def is_compile_receipt(entry: object) -> bool:
    """True only for ``type == "compile"`` self-performance receipts."""
    return receipt_kind(entry) == "compile"


def is_tier4_runtime_cell(cell_id: object) -> bool:
    """True for Tier-4 single-shot runtime program cells (display label).

    These cells only ever carry ``cold-e2e`` binary execution/startup
    measurements, never compiler self-performance.
    """
    return (
        isinstance(cell_id, str)
        and cell_id.startswith(TIER4_RUNTIME_CELL_PREFIXES)
    )


def _compile_cell_key(entry: dict) -> str | None:
    """Self-performance key for one compile receipt, else None.

    Keys fan out over compiler x scope (``--compile`` matrices one
    ``(modules, functions, seed)`` triple out over compilers, scopes,
    prunes, and opts), so the key carries all four coordinates.
    """
    benchmark = entry.get("benchmark")
    variant = entry.get("variant")
    compiler = entry.get("compiler")
    scope = entry.get("scope")
    if not benchmark or not variant or not compiler or not scope:
        return None
    return f"{benchmark}:{variant}:{compiler}:{scope}"


def _compile_wall_ms(entry: dict) -> float | None:
    """Compile wall time in ms for one receipt, else None (pure).

    Only genuine ``ok`` measurements with a strictly positive finite
    ``wall_ns`` qualify; timeouts, failures, and missing toolchains
    never enter self-performance metrics (INV-TEST-002).
    """
    if entry.get("status") != "ok":
        return None
    wall_ns = entry.get("wall_ns")
    if isinstance(wall_ns, bool):
        return None
    if (
        not isinstance(wall_ns, (int, float))
        or not math.isfinite(wall_ns)
        or wall_ns <= 0
    ):
        return None
    return float(wall_ns) / 1e6


def compile_cells_to_map(cells: list[dict]) -> dict[str, dict[str, object]]:
    """Reduce ``type == "compile"`` receipts to self-performance metrics.

    Returns ``{compile_key: {benchmark, variant, compiler, scope,
    wall_ms, status}}`` over ``ok`` receipts with positive finite
    ``wall_ns`` only. Runtime cells (``type != "compile"``), failed or
    censored compiles, and malformed records are refused silently and
    never averaged in (INV-TEST-002, INV-TEST-003).
    """
    out: dict[str, dict[str, object]] = {}
    for entry in cells:
        if not isinstance(entry, dict) or not is_compile_receipt(entry):
            continue
        key = _compile_cell_key(entry)
        if key is None:
            continue
        wall_ms = _compile_wall_ms(entry)
        if wall_ms is None:
            continue
        out[key] = {
            "benchmark": entry.get("benchmark"),
            "variant": entry.get("variant"),
            "compiler": entry.get("compiler"),
            "scope": entry.get("scope"),
            "wall_ms": wall_ms,
            "status": entry.get("status"),
        }
    return out


def compile_failed_cell_ids(cells: list[dict]) -> set[str]:
    """Compile keys present but carrying no usable self-perf measurement.

    Used to clear stale recorded compiles on re-ingest (mirroring
    :func:`bench_failed_cell_ids` for runtime cells).
    """
    failed: set[str] = set()
    accepted = compile_cells_to_map(cells)
    for entry in cells:
        if not isinstance(entry, dict) or not is_compile_receipt(entry):
            continue
        key = _compile_cell_key(entry)
        if key is None:
            continue
        if key not in accepted:
            failed.add(key)
    return failed


def build_compile_summary(
    compile_cells: dict | None,
) -> dict:
    """Honest compiler self-performance summary for a snapshot.

    ``compile_cells`` maps compile keys to measurement dicts (see
    :func:`compile_cells_to_map`). Missing, empty, or malformed input
    yields ``status == "UNRUN"`` with a ``"not yet recorded"`` note —
    never a cold-e2e startup fallback (INV-TEST-002).
    """
    cells: dict[str, dict[str, object]] = {}
    if isinstance(compile_cells, dict):
        for key, value in compile_cells.items():
            if not isinstance(key, str) or not isinstance(value, dict):
                continue
            wall_ms = value.get("wall_ms")
            if (
                isinstance(wall_ms, bool)
                or not isinstance(wall_ms, (int, float))
                or not math.isfinite(wall_ms)
                or wall_ms <= 0
            ):
                continue
            cells[key] = dict(value)
    if not cells:
        return {
            "status": COMPILE_STATUS_UNRUN,
            "cells": {},
            "count": 0,
            "note": (
                "compiler self-performance not yet recorded "
                "(no type=\"compile\" telemetry ingested; "
                "cold-e2e Tier-4 startup ratios are runtime "
                "measurements, never a compiler substitute)"
            ),
        }
    return {
        "status": COMPILE_STATUS_RECORDED,
        "cells": cells,
        "count": len(cells),
        "note": (
            f"{len(cells)} compiler self-performance measurement(s) "
            "from type=\"compile\" telemetry"
        ),
    }


def tier4_split_section(snapshot: dict) -> dict:
    """Data model separating Tier-4 runtime rows from self-performance.

    Returns ``{"runtime_cells", "compile"}`` where ``runtime_cells``
    lists Tier-4 runtime-only cells resolved in the snapshot cold map
    (each explicitly labeled ``mode == "cold-e2e"`` binary
    execution/startup, never compiler self-performance) and
    ``compile`` is the snapshot ``compile_summary`` (``UNRUN`` with a
    ``"not yet recorded"`` note when no compile telemetry exists).
    Pure; malformed snapshots degrade to empty rows + ``UNRUN``.
    """
    runtime_cells: list[dict] = []
    cells = snapshot.get("cells") if isinstance(snapshot, dict) else None
    if isinstance(cells, dict):
        for cell_id in sorted(cells):
            if not is_tier4_runtime_cell(cell_id):
                continue
            entry = cells.get(cell_id)
            if not isinstance(entry, dict):
                continue
            ratio = entry.get("cold_ratio")
            if (
                isinstance(ratio, bool)
                or not isinstance(ratio, (int, float))
                or not math.isfinite(ratio)
                or ratio <= 0
            ):
                continue
            runtime_cells.append({
                "cell": cell_id,
                "mode": "cold-e2e",
                "what": (
                    "runtime binary execution/startup "
                    "(not compiler self-performance)"
                ),
                "native_ms": entry.get("native_cold_ms"),
                "jvm_ms": entry.get("jvm_cold_ms"),
                "cold_ratio": float(ratio),
            })
    raw_summary = (
        snapshot.get("compile_summary")
        if isinstance(snapshot, dict) else None
    )
    compile_cells = (
        raw_summary.get("cells")
        if isinstance(raw_summary, dict) else None
    )
    compile_summary = build_compile_summary(
        compile_cells if isinstance(compile_cells, dict) else None
    )
    if isinstance(raw_summary, dict) and isinstance(
        raw_summary.get("status"), str
    ):
        compile_summary["status"] = str(raw_summary["status"])
    return {"runtime_cells": runtime_cells, "compile": compile_summary}


def render_tier4_split_markdown(snapshot: dict) -> str:
    """Markdown table/panel for the Tier-4 compile vs runtime split."""
    section = tier4_split_section(snapshot)
    snap_id = snapshot.get("id", "?") if isinstance(snapshot, dict) else "?"
    out = [
        "## Tier-4 runtime vs compiler self-performance "
        f"(`{snap_id}`)",
        "",
        "_Tier-4 single-shot programs (`compile-module-graph`, "
        "`self-compile-hello`) run as `mode: \"cold-e2e\"` runtime binary "
        "execution/startup; their ratios never measure the compiler. "
        "Compiler self-performance comes only from `type: \"compile\"` "
        "telemetry (`--compile`)._",
        "",
        "| Cell | Mode | Native ms | JVM ms | Cold ratio | What it measures |",
        "| --- | --- | --- | --- | --- | --- |",
    ]
    rows = section["runtime_cells"]
    if rows:
        for row in rows:
            out.append(
                f"| `{row['cell']}` | `{row['mode']}` | "
                f"{fmt_ms(row['native_ms'])} | {fmt_ms(row['jvm_ms'])} | "
                f"{fmt_ratio(row['cold_ratio'])} | {row['what']} |"
            )
    else:
        out.append(
            "| _no Tier-4 runtime cells resolved_ | n/a | n/a | n/a | n/a | "
            "no cold-e2e Tier-4 binary executions recorded |"
        )
    out += ["", "### Compiler self-performance", ""]
    compile_summary = section["compile"]
    if compile_summary["status"] == COMPILE_STATUS_RECORDED:
        out += [
            "| Compile cell | Compiler | Scope | Wall ms |",
            "| --- | --- | --- | --- |",
        ]
        for key in sorted(compile_summary["cells"]):
            entry = compile_summary["cells"][key]
            out.append(
                f"| `{key}` | `{entry.get('compiler')}` | "
                f"`{entry.get('scope')}` | "
                f"{fmt_ms(entry.get('wall_ms'))} |"
            )
    else:
        out.append(
            f"`{COMPILE_STATUS_UNRUN}` \u2014 {compile_summary['note']}"
        )
    out.append("")
    return "\n".join(out)


def render_tier4_split_html(snapshot: dict) -> str:
    """HTML panel for the Tier-4 compile vs runtime split."""
    section = tier4_split_section(snapshot)
    snap_id = snapshot.get("id", "?") if isinstance(snapshot, dict) else "?"
    parts = [
        "<section class=\"tier4-split\">",
        f"<h2>4c \u00b7 Tier-4 runtime vs compiler self-performance "
        f"(<code>{xml_escape(str(snap_id))}</code>)</h2>",
        "<p class=\"legend\">Tier-4 single-shot programs run as "
        "<code>mode: &quot;cold-e2e&quot;</code> runtime binary "
        "execution/startup; their ratios never measure the compiler. "
        "Compiler self-performance comes only from "
        "<code>type: &quot;compile&quot;</code> telemetry "
        "(<code>--compile</code>).</p>",
        "<table><tr><th>Cell</th><th>Mode</th><th>Native ms</th>"
        "<th>JVM ms</th><th>Cold ratio</th><th>What it measures</th></tr>",
    ]
    rows = section["runtime_cells"]
    if rows:
        for row in rows:
            parts.append(
                f"<tr><td>{xml_escape(str(row['cell']))}</td>"
                f"<td><code>{xml_escape(str(row['mode']))}</code></td>"
                f"<td class='num'>{fmt_ms(row['native_ms'])}</td>"
                f"<td class='num'>{fmt_ms(row['jvm_ms'])}</td>"
                f"<td class='num'>{fmt_ratio(row['cold_ratio'])}</td>"
                f"<td>{xml_escape(str(row['what']))}</td></tr>"
            )
    else:
        parts.append(
            "<tr><td><i>no Tier-4 runtime cells resolved</i></td>"
            "<td>n/a</td><td class='num'>n/a</td>"
            "<td class='num'>n/a</td><td class='num'>n/a</td>"
            "<td>no cold-e2e Tier-4 binary executions recorded</td></tr>"
        )
    parts.append("</table>")
    parts.append("<h3>Compiler self-performance</h3>")
    compile_summary = section["compile"]
    if compile_summary["status"] == COMPILE_STATUS_RECORDED:
        parts.append(
            "<table><tr><th>Compile cell</th><th>Compiler</th>"
            "<th>Scope</th><th>Wall ms</th></tr>"
        )
        for key in sorted(compile_summary["cells"]):
            entry = compile_summary["cells"][key]
            parts.append(
                f"<tr><td>{xml_escape(str(key))}</td>"
                f"<td><code>{xml_escape(str(entry.get('compiler')))}</code></td>"
                f"<td><code>{xml_escape(str(entry.get('scope')))}</code></td>"
                f"<td class='num'>{fmt_ms(entry.get('wall_ms'))}</td></tr>"
            )
        parts.append("</table>")
    else:
        parts.append(
            f"<p><code>{COMPILE_STATUS_UNRUN}</code> \u2014 "
            f"{xml_escape(str(compile_summary['note']))}</p>"
        )
    parts.append("</section>")
    return "\n".join(parts)


# --------------------------------------------------------------------------
# Snapshot construction
# --------------------------------------------------------------------------

def load_tier_map(manifest_path: str | Path = SUITE_MANIFEST) -> dict[str, str]:
    """Map benchmark family id -> ``tier<N>`` from the suite manifest."""
    try:
        manifest = json.loads(Path(manifest_path).read_text(encoding="utf-8"))
    except OSError:
        return {}
    tiers: dict[str, str] = {}
    for family in manifest.get("families", []):
        family_id = family.get("id")
        tier = family.get("tier")
        if family_id is not None and tier is not None:
            tiers[str(family_id)] = f"tier{tier}"
    return tiers


def _carry_mode_ci(
    src: dict, dst: dict, *, kind: str
) -> None:
    """Carry one mode's CI bounds into a merged cell entry.

    Warm sets both the mode keys (``warm_ci_lo/hi``) and the legacy
    ``ci_lo``/``ci_hi``; cold sets only ``cold_ci_lo/hi`` plus the legacy
    keys as a cold-only fallback, never overwriting warm. Explicit mode
    keys win over legacy keys on the source side (legacy-only sources
    predate the split and carry the mode's own CI).
    """
    legacy_keys = ("ci_lo", "ci_hi")
    mode_keys = (
        ("warm_ci_lo", "warm_ci_hi")
        if kind == "warm"
        else ("cold_ci_lo", "cold_ci_hi")
    )
    for legacy_key, mode_key in zip(legacy_keys, mode_keys):
        bound = _finite_cell_number(src.get(mode_key))
        if bound is None:
            bound = _finite_cell_number(src.get(legacy_key))
        if bound is None:
            continue
        dst[mode_key] = bound
        if kind == "warm" or dst.get(legacy_key) is None:
            dst[legacy_key] = bound


def build_cells(
    warm: dict[str, dict[str, float]],
    cold: dict[str, dict[str, float]],
) -> dict[str, dict[str, float | None]]:
    """Merge warm + cold maps into the snapshot ``cells`` ledger shape.

    CI bounds stay mode-specific (``warm_ci_lo/hi`` vs ``cold_ci_lo/hi``);
    ``ci_lo``/``ci_hi`` equal the warm CI when warm is present and fall
    back to cold otherwise. Host-noise telemetry aggregates across modes
    (``max`` load, ``or`` noise). No dashboard table renders per-cell
    CIs today, so no formatter change is needed beyond the split keys.
    """
    cells: dict[str, dict[str, float | None]] = {}
    for cell_id in sorted(set(warm) | set(cold)):
        entry: dict[str, float | None] = {
            "native_warm_ms": None,
            "jvm_warm_ms": None,
            "warm_ratio": None,
            "log10_warm_ratio": None,
            "native_cold_ms": None,
            "jvm_cold_ms": None,
            "cold_ratio": None,
            "ci_lo": None,
            "ci_hi": None,
            "warm_ci_lo": None,
            "warm_ci_hi": None,
            "cold_ci_lo": None,
            "cold_ci_hi": None,
            "max_loadavg_1m": None,
            "noisy_host": False,
            "alloc_bytes": None,
            "spec_attempts": None,
            "spec_successes": None,
            "spec_aborts": None,
            "sp_single_fiber_unbounded": None,
        }
        w = warm.get(cell_id)
        if w is not None:
            entry["native_warm_ms"] = w["native_ms"]
            entry["jvm_warm_ms"] = w["jvm_ms"]
            entry["warm_ratio"] = w["ratio"]
            entry["log10_warm_ratio"] = math.log10(w["ratio"])
            _carry_mode_ci(w, entry, kind="warm")
            _merge_cell_noise(w, entry)
        c = cold.get(cell_id)
        if c is not None:
            cold_native = c.get("native_ms", c.get("native_cold_ms"))
            cold_jvm = c.get("jvm_ms", c.get("jvm_cold_ms"))
            cold_ratio = c.get("ratio", c.get("cold_ratio"))
            entry["native_cold_ms"] = cold_native
            entry["jvm_cold_ms"] = cold_jvm
            entry["cold_ratio"] = cold_ratio
            _carry_mode_ci(c, entry, kind="cold")
            _merge_cell_noise(c, entry)
        # Sidecar telemetry is cell-level: warm wins, cold only fills gaps.
        for sidecar_key in _SIDECAR_CELL_KEYS:
            if w is not None and sidecar_key in w:
                entry[sidecar_key] = w[sidecar_key]
            elif c is not None and sidecar_key in c:
                entry[sidecar_key] = c[sidecar_key]
        cells[cell_id] = entry
    return cells


def summarize_ratios(ratios: list[float]) -> dict[str, float | None]:
    """Geomean / median / min / max summary of strictly positive ratios."""
    valid = [r for r in ratios if math.isfinite(r) and r > 0]
    return {
        "count": len(valid),
        "geomean": safe_geomean(valid),
        "log10_geomean": (
            math.log10(safe_geomean(valid))
            if safe_geomean(valid) is not None
            else None
        ),
        "median": quantile(sorted(valid), 0.5),
        "min": min(valid) if valid else None,
        "max": max(valid) if valid else None,
    }


def tier_geomeans(
    cells: dict[str, dict[str, float | None]],
    tier_map: dict[str, str],
    ratio_key: str = "warm_ratio",
) -> dict[str, float | None]:
    """Geometric mean ratio per tier (families grouped via the manifest)."""
    buckets: dict[str, list[float]] = {}
    for cell_id, entry in cells.items():
        ratio = entry.get(ratio_key)
        if not isinstance(ratio, (int, float)) or not math.isfinite(ratio):
            continue
        if ratio <= 0:
            continue
        family = cell_id.split(":")[0]
        buckets.setdefault(tier_map.get(family, "unclassified"), []).append(
            float(ratio)
        )
    return {tier: safe_geomean(vals) for tier, vals in sorted(buckets.items())}


def snapshot_is_noisy(
    ncpu: object, max_loadavg_1m: object
) -> bool:
    """True when the 1-minute host load exceeds the CPU count."""
    if isinstance(ncpu, bool) or isinstance(max_loadavg_1m, bool):
        return False
    if not isinstance(ncpu, (int, float)):
        return False
    if not isinstance(max_loadavg_1m, (int, float)):
        return False
    if not (math.isfinite(ncpu) and math.isfinite(max_loadavg_1m)):
        return False
    return ncpu > 0 and max_loadavg_1m > ncpu


def summary_host_env(summary: object) -> dict:
    """Host provenance from a campaign summary.json (tolerant).

    Preserves ``host``, ``ncpu`` and ``max_loadavg_1m`` from
    ``summary.get("environment", {})`` when present; absent or
    non-finite values are dropped so snapshots stay backward
    compatible.
    """
    if not isinstance(summary, dict):
        return {}
    env = summary.get("environment")
    if not isinstance(env, dict):
        return {}
    out: dict = {}
    host = env.get("host")
    if isinstance(host, str) and host.strip():
        out["host"] = host
    ncpu = env.get("ncpu")
    if (
        isinstance(ncpu, (int, float))
        and not isinstance(ncpu, bool)
        and math.isfinite(ncpu)
        and ncpu > 0
    ):
        out["ncpu"] = ncpu
    max_load = env.get("max_loadavg_1m")
    if (
        isinstance(max_load, (int, float))
        and not isinstance(max_load, bool)
        and math.isfinite(max_load)
    ):
        out["max_loadavg_1m"] = float(max_load)
    return out


def _merge_bench_env(accum: dict, file_env: dict) -> bool:
    """Fold one ingested summary's host env into the snapshot env.

    ``max_loadavg_1m`` takes ``max(...)`` across files so a noisy file is
    never masked by an earlier quiet one; ``host``/``ncpu`` keep the
    first present value. Returns this file's host-noise verdict,
    recomputed against its own ``ncpu`` (falling back to the accumulator,
    then ``os.cpu_count()``).
    """
    for env_key, env_val in file_env.items():
        if env_key == "max_loadavg_1m":
            prev = _finite_cell_number(accum.get("max_loadavg_1m"))
            if prev is None:
                accum["max_loadavg_1m"] = float(env_val)
            else:
                accum["max_loadavg_1m"] = max(prev, float(env_val))
        else:
            accum.setdefault(env_key, env_val)
    ncpu = file_env.get("ncpu", accum.get("ncpu"))
    if not (
        isinstance(ncpu, (int, float)) and not isinstance(ncpu, bool)
    ):
        try:
            ncpu = os.cpu_count()
        except (AttributeError, NotImplementedError, OSError):
            ncpu = None
    return snapshot_is_noisy(ncpu, file_env.get("max_loadavg_1m"))


def make_snapshot(
    *,
    snapshot_id: str,
    timestamp: str,
    commit: str,
    label: str,
    warm: dict[str, dict[str, float]],
    cold: dict[str, dict[str, float]],
    tier_map: dict[str, str] | None = None,
    method: dict | None = None,
    host: str | None = None,
    ncpu: int | float | None = None,
    max_loadavg_1m: float | None = None,
    noisy_host: bool | None = None,
    compile_cells: dict | None = None,
) -> dict:
    """Assemble a snapshot object for the history ledger."""
    tiers = tier_map if tier_map is not None else load_tier_map()
    cells = build_cells(warm, cold)
    warm_ratios = [
        e["warm_ratio"]
        for e in cells.values()
        if isinstance(e["warm_ratio"], (int, float))
    ]
    cold_ratios = [
        e["cold_ratio"]
        for e in cells.values()
        if isinstance(e["cold_ratio"], (int, float))
    ]
    warm_stats = summarize_ratios([float(r) for r in warm_ratios])
    cold_stats = summarize_ratios([float(r) for r in cold_ratios])
    snapshot: dict = {
        "id": snapshot_id,
        "timestamp": timestamp,
        "commit": commit,
        "label": label,
        "method": method or {},
        "host": host,
        "ncpu": ncpu,
        "max_loadavg_1m": max_loadavg_1m,
        "noisy_host": noisy_host,
        "suite_summary": {
            "paired_cells": warm_stats["count"],
            "geomean_warm_ratio": warm_stats["geomean"],
            "log10_geomean_warm_ratio": warm_stats["log10_geomean"],
            "median_warm_ratio": warm_stats["median"],
            "min_warm_ratio": warm_stats["min"],
            "max_warm_ratio": warm_stats["max"],
            "geomean_cold_ratio": cold_stats["geomean"],
            "log10_geomean_cold_ratio": cold_stats["log10_geomean"],
            "median_cold_ratio": cold_stats["median"],
            "min_cold_ratio": cold_stats["min"],
            "max_cold_ratio": cold_stats["max"],
            "paired_cold_cells": cold_stats["count"],
        },
        "tier_geomeans": {
            "warm": tier_geomeans(cells, tiers, "warm_ratio"),
            "cold": tier_geomeans(cells, tiers, "cold_ratio"),
        },
        "cells": cells,
        # Compiler self-performance rides alongside runtime cells but is
        # never derived from them: missing compile telemetry stays
        # UNRUN (see Note [Tier-4 Compile vs Cold-E2E Split]).
        "compile_summary": build_compile_summary(compile_cells),
    }
    return snapshot


# --------------------------------------------------------------------------
# nofib ingestion (scripts/run_nofib.py JSON)
# --------------------------------------------------------------------------

def _is_ok_nofib_result(entry: dict) -> bool:
    if entry.get("status") != _OK_NOFIB_STATUS:
        return False
    if entry.get("ok") is not True:
        return False
    status = str(entry.get("status", ""))
    if status.startswith("blocked:"):
        return False
    return True


# NoFib JVM variants accepted into each ledger slot. ``nofib_summary``
# is strictly the Temurin slot; GraalVM runs use ``graal_nofib_summary``
# via ``attach_graal_nofib`` / ``--ingest-graal-nofib-json`` (Wave 25
# post-mortem: a ``jvm_variant: "graal"`` payload was ingested into the
# Temurin slot, swinging the headline NoFib geomean).
_TEMURIN_NOFIB_VARIANTS = ("", "temurin", "hotspot")
_GRAAL_NOFIB_VARIANTS = ("", "graal", "graalvm")

# NoFib input-size speeds (``scripts/run_nofib.py --speed``). The
# canonical ``nofib_summary`` / ``graal_nofib_summary`` slots are strictly
# the ``fast`` slots; ``norm`` / ``slow`` runs live in the stratified
# ``nofib_norm_summary`` / ``nofib_slow_summary`` (and Graal equivalents)
# so a ``norm``/``slow`` run can never pollute the longitudinal ``fast``
# geomean.
_NOFIB_SPEEDS = ("fast", "norm", "slow")
_NOFIB_SPEED_SLOTS: dict[tuple[str, str], str] = {
    ("temurin", "fast"): "nofib_summary",
    ("temurin", "norm"): "nofib_norm_summary",
    ("temurin", "slow"): "nofib_slow_summary",
    ("graal", "fast"): "graal_nofib_summary",
    ("graal", "norm"): "graal_nofib_norm_summary",
    ("graal", "slow"): "graal_nofib_slow_summary",
}


def _normalize_nofib_speed(nofib_data: dict) -> str:
    """Normalized NoFib input-size speed (``"fast"`` when absent/empty)."""
    raw = nofib_data.get("speed")
    if raw is None or (isinstance(raw, str) and not raw.strip()):
        return "fast"
    speed = str(raw).strip().lower()
    if speed not in _NOFIB_SPEEDS:
        raise ValueError(
            "perf_dashboard: nofib JSON has unsupported "
            f"speed={raw!r} (expected one of 'fast', 'norm', 'slow')"
        )
    return speed


def _nofib_entry_ms(entry: dict) -> tuple[float | None, float | None]:
    """Per-entry ``(native_ms, jvm_ms)`` medians, or ``(None, None)``.

    Accepts both ``*_ms_median`` (current ``run_nofib.py``) and
    ``*_median_ms`` spellings; non-positive/non-finite values are
    treated as absent so startup-cancelled marginal slopes only use
    genuine measurements.
    """
    native = entry.get("native_ms_median")
    if native is None:
        native = entry.get("native_median_ms")
    jvm = entry.get("jvm_ms_median")
    if jvm is None:
        jvm = entry.get("jvm_median_ms")
    if (
        isinstance(native, (int, float))
        and isinstance(jvm, (int, float))
        and math.isfinite(native)
        and math.isfinite(jvm)
        and native > 0
        and jvm > 0
    ):
        return float(native), float(jvm)
    return None, None


def _nofib_variant(nofib_data: dict) -> str | None:
    """Normalized ``jvm_variant`` (None when the payload names none)."""
    variant = nofib_data.get("jvm_variant")
    if variant is None:
        return None
    return str(variant).strip().lower()


def _valid_inner_ratio_value(entry: dict) -> float | None:
    """Per-entry compute ratio, or None when absent/malformed (pure).

    Prefers the canonical ``inner_ratio_jvm_native`` (pure Haskell
    compute, excluding JVM/AOT startup) with a fallback to the legacy
    ``inner_ratio`` spelling from older ``run_nofib.py`` payloads.
    Non-positive/non-finite values are refused, never averaged in
    (INV-TEST-002, INV-TEST-003).
    """
    for key in ("inner_ratio_jvm_native", "inner_ratio"):
        value = entry.get(key)
        if isinstance(value, bool):
            continue
        if isinstance(value, (int, float)) and math.isfinite(value):
            if value > 0:
                return float(value)
    return None


def _valid_startup_ms_value(entry: dict, key: str) -> float | None:
    """Per-entry startup overhead in ms, or None when absent/malformed."""
    value = entry.get(key)
    if isinstance(value, bool):
        return None
    if (
        isinstance(value, (int, float))
        and math.isfinite(value)
        and value >= 0
    ):
        return float(value)
    return None


def _sanitize_nofib_aot_block(raw: object) -> dict | None:
    """Sanitized ``"aot"`` telemetry block, or None when unusable (pure).

    Field-wise graceful degradation (INV-TEST-002): a malformed
    ``aot_train_ms`` (negative/NaN/non-numeric) becomes ``None`` rather
    than a fabricated number, and a non-dict payload drops the block
    entirely. Never raises, never contaminates ratio statistics.
    """
    if not isinstance(raw, dict):
        return None
    train = raw.get("aot_train_ms")
    train_ms: float | None = None
    if (
        isinstance(train, (int, float))
        and not isinstance(train, bool)
        and math.isfinite(train)
        and train >= 0
    ):
        train_ms = float(train)
    cache_bytes: int | None = None
    raw_bytes = raw.get("aot_cache_bytes")
    if (
        isinstance(raw_bytes, (int, float))
        and not isinstance(raw_bytes, bool)
        and math.isfinite(raw_bytes)
        and raw_bytes >= 0
        and float(raw_bytes).is_integer()
    ):
        cache_bytes = int(raw_bytes)
    mode = raw.get("aot_mode")
    mode_str = str(mode).strip() if isinstance(mode, str) and mode.strip() else "unknown"
    return {
        "aot_train_ms": train_ms,
        "aot_cache_bytes": cache_bytes,
        "aot_cache_hit": raw.get("aot_cache_hit") is True,
        "aot_mode": mode_str,
    }


def _build_nofib_summary(nofib_data: dict) -> dict:
    """Build a NoFib summary dict from byte-identical passes only.

    Oracle-failed or ``blocked:*`` benchmarks are never averaged in
    (INV-TEST-002, INV-TEST-003).
    """
    if not isinstance(nofib_data, dict):
        raise ValueError("perf_dashboard: nofib JSON must be an object")
    results = nofib_data.get("results")
    if not isinstance(results, list):
        raise ValueError(
            "perf_dashboard: nofib JSON missing required field 'results'"
        )
    ok_entries = []
    for entry in results:
        if not isinstance(entry, dict) or not _is_ok_nofib_result(entry):
            continue
        ratio = entry.get("ratio_jvm_native")
        if not isinstance(ratio, (int, float)) or not math.isfinite(ratio):
            continue
        if ratio <= 0:
            continue
        ok_entries.append(entry)
    ratios = [float(e["ratio_jvm_native"]) for e in ok_entries]
    by_category: dict[str, list[float]] = {}
    for entry in ok_entries:
        by_category.setdefault(str(entry.get("category", "unknown")), []).append(
            float(entry["ratio_jvm_native"])
        )
    ordered = sorted(ratios)
    slowest = max(
        ok_entries, key=lambda e: float(e["ratio_jvm_native"])
    ) if ok_entries else None
    fastest = min(
        ok_entries, key=lambda e: float(e["ratio_jvm_native"])
    ) if ok_entries else None
    geomean_ratio = safe_geomean(ratios)
    nofib_env = nofib_data.get("environment")
    nofib_host: str | None = None
    if isinstance(nofib_env, dict):
        candidate = nofib_env.get("host")
        if isinstance(candidate, str) and candidate.strip():
            nofib_host = candidate
    if nofib_host is None:
        candidate = nofib_data.get("host")
        if isinstance(candidate, str) and candidate.strip():
            nofib_host = candidate
    benchmarks: dict[str, dict] = {}
    inner_ratios: list[float] = []
    jvm_startups: list[float] = []
    for entry in ok_entries:
        record: dict = {
            "category": str(entry.get("category", "unknown")),
            "ratio": float(entry["ratio_jvm_native"]),
        }
        native_ms, jvm_ms = _nofib_entry_ms(entry)
        if native_ms is not None and jvm_ms is not None:
            record["native_ms"] = native_ms
            record["jvm_ms"] = jvm_ms
        inner_ratio = _valid_inner_ratio_value(entry)
        if inner_ratio is not None:
            inner_ratios.append(inner_ratio)
            record["inner_ratio_jvm_native"] = inner_ratio
        jvm_startup = _valid_startup_ms_value(entry, "jvm_startup_ms")
        if jvm_startup is not None:
            jvm_startups.append(jvm_startup)
            record["jvm_startup_ms"] = jvm_startup
        native_startup = _valid_startup_ms_value(entry, "native_startup_ms")
        if native_startup is not None:
            record["native_startup_ms"] = native_startup
        benchmarks[str(entry.get("benchmark"))] = record
    inner_geomean_ratio = safe_geomean(inner_ratios) if inner_ratios else None
    ordered_startups = sorted(jvm_startups)
    median_jvm_startup_ms = (
        quantile(ordered_startups, 0.50) if ordered_startups else None
    )
    summary: dict = {
        "benchmarks": benchmarks,
        "speed": _normalize_nofib_speed(nofib_data),
        "passed": len(ok_entries),
        "total": len(results),
        "geomean_ratio": geomean_ratio,
        "log10_geomean_ratio": (
            math.log10(geomean_ratio) if geomean_ratio is not None else None
        ),
        "category_geomeans": {
            cat: safe_geomean(vals) for cat, vals in sorted(by_category.items())
        },
        "p10_ratio": quantile(ordered, 0.10),
        "p50_ratio": quantile(ordered, 0.50),
        "p90_ratio": quantile(ordered, 0.90),
        "min_ratio": ordered[0] if ordered else None,
        "max_ratio": ordered[-1] if ordered else None,
        "slowest": (
            {
                "benchmark": slowest.get("benchmark"),
                "category": slowest.get("category"),
                "ratio": float(slowest["ratio_jvm_native"]),
            }
            if slowest is not None
            else None
        ),
        "fastest": (
            {
                "benchmark": fastest.get("benchmark"),
                "category": fastest.get("category"),
                "ratio": float(fastest["ratio_jvm_native"]),
            }
            if fastest is not None
            else None
        ),
    }
    if nofib_host is not None:
        summary["host"] = nofib_host
    # Lane 105: compute (inner, excl. JVM/AOT startup) and AOT training /
    # startup overhead are ingested as SEPARATE values alongside — never
    # inside — the wall-clock ``geomean_ratio`` (INV-TEST-003: the wall
    # geomean above is byte-identical to before). Historical payloads
    # without these fields degrade to ``None`` (rendered as ``—`` with a
    # "pre-split wall only" note), never to fabricated numbers.
    summary["inner_geomean_ratio"] = inner_geomean_ratio
    summary["log10_inner_geomean_ratio"] = (
        math.log10(inner_geomean_ratio)
        if inner_geomean_ratio is not None
        else None
    )
    summary["median_jvm_startup_ms"] = median_jvm_startup_ms
    sanitized_aot = _sanitize_nofib_aot_block(nofib_data.get("aot"))
    if sanitized_aot is not None:
        summary["aot"] = sanitized_aot
    return summary


def _extract_nofib_host(nofib_data: dict) -> str | None:
    """Host provenance from a NoFib payload (tolerant)."""
    if not isinstance(nofib_data, dict):
        return None
    env = nofib_data.get("environment")
    if isinstance(env, dict):
        candidate = env.get("host")
        if isinstance(candidate, str) and candidate.strip():
            return candidate
    candidate = nofib_data.get("host")
    if isinstance(candidate, str) and candidate.strip():
        return candidate
    return None


def _explicit_nofib_speed(nofib_data: dict) -> str | None:
    """Explicit ``speed`` token, or None when the payload names none."""
    raw = nofib_data.get("speed")
    if raw is None or (isinstance(raw, str) and not raw.strip()):
        return None
    return str(raw).strip().lower()


def _reject_non_fast_nofib_speed(
    nofib_data: dict, norm_flag: str, slow_flag: str,
) -> None:
    """Reject ``norm``/``slow`` payloads from a canonical ``fast`` slot."""
    explicit = _explicit_nofib_speed(nofib_data)
    if explicit in ("norm", "slow"):
        expected = norm_flag if explicit == "norm" else slow_flag
        raise ValueError(
            "perf_dashboard: refusing to ingest speed="
            f"{explicit!r} NoFib JSON into the canonical 'fast' slot "
            f"(use {expected} instead so the longitudinal 'fast' geomean "
            "stays unpolluted)"
        )


def attach_nofib(
    snapshot: dict,
    nofib_data: dict,
    expected_jvm_variant: str | None = "temurin",
    allow_cross_host: bool = False,
) -> dict:
    """Attach a ``nofib_summary`` built only from byte-identical passes.

    Oracle-failed or ``blocked:*`` benchmarks are never averaged in
    (INV-TEST-002, INV-TEST-003). ``nofib_summary`` is strictly the
    Temurin slot: payloads whose ``jvm_variant`` is neither absent nor
    Temurin/``hotspot`` are rejected (ingest those via
    ``attach_graal_nofib`` / ``--ingest-graal-nofib-json`` instead), so a
    GraalVM NoFib run can never overwrite the Temurin headline geomean.
    The ``fast`` slot is also speed-guarded: payloads explicitly naming
    ``speed`` ``"norm"``/``"slow"`` are rejected (ingest those via
    ``attach_nofib_speed`` / ``--ingest-nofib-norm-json`` /
    ``--ingest-nofib-slow-json`` instead).
    """
    if not isinstance(nofib_data, dict):
        raise ValueError("perf_dashboard: nofib JSON must be an object")
    _reject_non_fast_nofib_speed(
        nofib_data, "--ingest-nofib-norm-json",
        "--ingest-nofib-slow-json",
    )
    if not allow_cross_host:
        nofib_host = _extract_nofib_host(nofib_data)
        snap_host = snapshot.get("host")
        if (
            nofib_host is not None
            and isinstance(snap_host, str)
            and snap_host
            and nofib_host != snap_host
        ):
            raise ValueError(
                "perf_dashboard: refusing cross-host NoFib ingest: nofib "
                f"host {nofib_host!r} != snapshot host {snap_host!r} "
                "(pass --allow-cross-host to override)"
            )
    variant = _nofib_variant(nofib_data)
    if expected_jvm_variant is None or (
        isinstance(expected_jvm_variant, str)
        and expected_jvm_variant.strip().lower() == "temurin"
    ):
        allowed = _TEMURIN_NOFIB_VARIANTS
    else:
        allowed = (str(expected_jvm_variant).strip().lower(),)
    if variant is not None and variant not in allowed:
        raise ValueError(
            "perf_dashboard: attach_nofib expected Temurin NoFib JSON "
            f"for snapshot['nofib_summary'], got jvm_variant={variant!r}; "
            "use --ingest-graal-nofib-json / attach_graal_nofib for "
            "GraalVM NoFib runs"
        )
    snapshot["nofib_summary"] = _build_nofib_summary(nofib_data)
    return snapshot


def attach_graal_nofib(
    snapshot: dict,
    nofib_data: dict,
    allow_cross_host: bool = False,
) -> dict:
    """Attach a ``graal_nofib_summary`` built only from byte-identical passes.

    Same structure as ``nofib_summary`` but written to the GraalVM slot.
    Payloads whose ``jvm_variant`` names Temurin are rejected (ingest
    those via ``attach_nofib`` / ``--ingest-nofib-json`` instead).
    The ``fast`` slot is also speed-guarded (use
    ``--ingest-graal-nofib-norm-json`` /
    ``--ingest-graal-nofib-slow-json`` for ``norm``/``slow`` runs).
    """
    if not isinstance(nofib_data, dict):
        raise ValueError("perf_dashboard: nofib JSON must be an object")
    _reject_non_fast_nofib_speed(
        nofib_data, "--ingest-graal-nofib-norm-json",
        "--ingest-graal-nofib-slow-json",
    )
    if not allow_cross_host:
        nofib_host = _extract_nofib_host(nofib_data)
        snap_host = snapshot.get("host")
        if (
            nofib_host is not None
            and isinstance(snap_host, str)
            and snap_host
            and nofib_host != snap_host
        ):
            raise ValueError(
                "perf_dashboard: refusing cross-host NoFib ingest: nofib "
                f"host {nofib_host!r} != snapshot host {snap_host!r} "
                "(pass --allow-cross-host to override)"
            )
    variant = _nofib_variant(nofib_data)
    if variant is not None and variant not in _GRAAL_NOFIB_VARIANTS:
        raise ValueError(
            "perf_dashboard: attach_graal_nofib expected GraalVM NoFib "
            f"JSON for snapshot['graal_nofib_summary'], got "
            f"jvm_variant={variant!r}; use --ingest-nofib-json / "
            "attach_nofib for Temurin NoFib runs"
        )
    snapshot["graal_nofib_summary"] = _build_nofib_summary(nofib_data)
    return snapshot


def attach_nofib_speed(
    snapshot: dict,
    nofib_data: dict,
    speed: str = "norm",
    variant: str = "temurin",
    allow_cross_host: bool = False,
) -> dict:
    """Attach a speed-stratified NoFib summary (``norm`` / ``slow``).

    ``variant="temurin"`` writes ``nofib_norm_summary`` /
    ``nofib_slow_summary``; ``variant="graal"`` writes
    ``graal_nofib_norm_summary`` / ``graal_nofib_slow_summary``.
    The payload's explicit ``speed`` must name the requested slot
    (absent/empty ``speed`` normalizes to ``"fast"`` and is rejected),
    the ``jvm_variant`` must satisfy the same slot rules as the matching
    ``fast`` ingestor, and the cross-host guard applies unless
    ``allow_cross_host`` is passed.
    """
    if not isinstance(nofib_data, dict):
        raise ValueError("perf_dashboard: nofib JSON must be an object")
    want = str(speed).strip().lower()
    if want not in ("norm", "slow"):
        raise ValueError(
            "perf_dashboard: attach_nofib_speed expects speed 'norm' or "
            f"'slow', got {speed!r}"
        )
    family = str(variant).strip().lower()
    if family not in ("temurin", "graal"):
        raise ValueError(
            "perf_dashboard: attach_nofib_speed expects variant 'temurin' "
            f"or 'graal', got {variant!r}"
        )
    got = _normalize_nofib_speed(nofib_data)
    if got != want:
        raise ValueError(
            "perf_dashboard: refusing to ingest speed="
            f"{got!r} NoFib JSON into the speed={want!r} slot"
        )
    if not allow_cross_host:
        nofib_host = _extract_nofib_host(nofib_data)
        snap_host = snapshot.get("host")
        if (
            nofib_host is not None
            and isinstance(snap_host, str)
            and snap_host
            and nofib_host != snap_host
        ):
            raise ValueError(
                "perf_dashboard: refusing cross-host NoFib ingest: nofib "
                f"host {nofib_host!r} != snapshot host {snap_host!r} "
                "(pass --allow-cross-host to override)"
            )
    jvm_variant = _nofib_variant(nofib_data)
    if family == "temurin":
        allowed = _TEMURIN_NOFIB_VARIANTS
    else:
        allowed = _GRAAL_NOFIB_VARIANTS
    if jvm_variant is not None and jvm_variant not in allowed:
        want_slot = "Temurin" if family == "temurin" else "GraalVM"
        raise ValueError(
            "perf_dashboard: attach_nofib_speed expected "
            f"{want_slot} NoFib JSON for the speed={want!r} slot, got "
            f"jvm_variant={jvm_variant!r}"
        )
    slot = _NOFIB_SPEED_SLOTS[(family, want)]
    snapshot[slot] = _build_nofib_summary(nofib_data)
    return snapshot


def load_nofib_json(path: str | Path) -> dict:
    data = json.loads(Path(path).read_text(encoding="utf-8"))
    if not isinstance(data, dict):
        raise ValueError(f"perf_dashboard: {path}: nofib JSON must be an object")
    return data


# --------------------------------------------------------------------------
# Multi-backend longitudinal support (Temurin/GraalVM JVM, CoreCLR, LLVM)
# --------------------------------------------------------------------------

# Expected full-suite cell population (39 benchmark cells). Non-JVM backends
# may come online with partial subsets; JVM's strict ``--tier all`` guardrail
# is unchanged (see ``--allow-partial-tier``), while partial non-JVM ingests
# require the separate ``--allow-partial-backend-cells`` flag.
EXPECTED_BACKEND_CELLS = 39

# First-class backend runtime descriptors. Colors use an Okabe-Ito-inspired
# colorblind-safe palette; Temurin warm/cold keep their historical colors so
# JVM-only histories render byte-identically to previous releases.
BACKENDS: dict[str, dict[str, str]] = {
    "temurin": {
        "label": "Temurin 25", "family": "jvm",
        "color": "#0f766e", "dash": "solid",
    },
    "graalvm": {
        "label": "GraalVM 25", "family": "jvm",
        "color": "#7c3aed", "dash": "solid",
    },
    "clr_net10": {
        "label": "CoreCLR 10", "family": "clr",
        "color": "#0072b2", "dash": "solid",
    },
    "clr_r2r": {
        "label": "CoreCLR 10 R2R", "family": "clr",
        "color": "#e69f00", "dash": "dashed",
    },
    "clr_nativeaot": {
        "label": "NativeAOT", "family": "clr",
        "color": "#d55e00", "dash": "solid",
    },
    "llvm_phaseb": {
        "label": "LLVM Phase B", "family": "llvm",
        "color": "#009e73", "dash": "solid",
    },
    "wasmgc_wasmtime47": {
        "label": "Wasmtime 47", "family": "wasm",
        "color": "#cc79a7", "dash": "solid",
    },
}

BACKEND_FAMILIES: dict[str, str] = {
    "jvm": "JVM (Temurin / GraalVM)",
    "clr": "CLR (CoreCLR 10 / R2R / NativeAOT)",
    "llvm": "LLVM Phase B",
    "wasm": "WasmGC (Wasmtime 47)",
}

# Per-backend summary metric keys recorded on snapshots (warm/cold geomeans
# plus NoFib summaries). ``graalvm_*`` is also recorded when GraalVM cells
# are present so the head-to-head table can compare all four families.
BACKEND_SUMMARY_KEYS = (
    "graalvm_warm",
    "graalvm_cold",
    "clr_net10_warm",
    "clr_net10_cold",
    "clr_r2r_cold",
    "clr_nativeaot_warm",
    "clr_nativeaot_cold",
    "llvm_phaseb_warm",
    "llvm_phaseb_cold",
    "wasmgc_wasmtime47_warm",
    "wasmgc_wasmtime47_cold",
)
BACKEND_NOFIB_KEYS = (
    "clr_nofib_summary",
    "llvm_phaseb_nofib_summary",
    "wasmgc_nofib_summary",
)

# Canonical runtime tokens accepted per backend in campaign cell JSON.
# ``runtime`` values are normalized with ``str().strip().lower()``.
_BACKEND_RUNTIME_ALIASES: dict[str, tuple[str, ...]] = {
    "temurin": ("temurin", "hotspot"),
    "graalvm": ("graalvm", "graal"),
    "clr_net10": ("clr_net10", "clr", "coreclr", "net10", "coreclr10"),
    "clr_r2r": ("clr_r2r", "r2r", "readytorun", "crossgen2"),
    "clr_nativeaot": ("clr_nativeaot", "nativeaot", "clr_aot", "aot"),
    "llvm_phaseb": ("llvm_phaseb", "llvm", "llvm-pb", "llvm_pb",
                    "phaseb", "phase-b"),
    "wasmgc_wasmtime47": (
        "wasmgc_wasmtime47", "wasmgc", "wasmtime", "wasmtime47",
        "wasm", "wasm-gc",
    ),
}

# Canonical 39-program suite cell accounting (Track F, Slot 9+).
# ``scripts/run_canonical_multibackend_suite35.py`` receipts use the
# ``ghcjvm-canonical-multibackend-receipt-v1`` schema with per-cell
# ``benchmark``/``variant``/``target``/``status``/``note`` records.
# Every genuinely failed or declined cell keeps its exact ``why-not``
# status + note as ``{backend}_why_not`` on the snapshot cell and
# renders as a hollow dot; paired cells keep their ratios. The full
# suite target is all 39/39 programs genuinely accounted for (paired
# or explicitly gapped), never fabricated.
EXPECTED_CANONICAL_CELLS = 39

CANONICAL_RECEIPT_SCHEMA = "ghcjvm-canonical-multibackend-receipt-v1"

# Canonical receipt ``target`` -> dashboard backend. Suite35 ``clr``
# legs run the ``.dll`` under ``dotnet`` (CoreCLR JIT), matching
# ``clr_net10`` semantics.
_CANONICAL_TARGET_BACKENDS: dict[str, str] = {
    "clr": "clr_net10",
    "llvm-pb": "llvm_phaseb",
    "wasmgc": "wasmgc_wasmtime47",
}

#: Exact canonical receipt ``target`` keys (no aliases).
CANONICAL_TARGET_KEYS: tuple[str, ...] = tuple(_CANONICAL_TARGET_BACKENDS)


def require_canonical_target(target: object) -> str:
    """Dashboard backend for an exact canonical receipt ``target``.

    Rejects aliases (``llvm``, ``wasm``, ``clr_net10``, ``jvm``,
    ``coreclr``), case/whitespace variants, and non-strings.
    """
    if not isinstance(target, str) or target not in _CANONICAL_TARGET_BACKENDS:
        raise ValueError(
            f"unrecognized target {target!r}: want exact canonical "
            f"target (one of {', '.join(CANONICAL_TARGET_KEYS)}); "
            "aliases are not accepted")
    return _CANONICAL_TARGET_BACKENDS[target]

# --------------------------------------------------------------------------
# INV-TEST-004: Cryptographic same-source ``.hs`` provenance gate.
#
# Every non-JVM or multi-backend bench/NoFib summary ingested for
# head-to-head ``.hs``-compiler claims MUST carry cryptographic provenance
# proving compilation of the EXACT SAME canonical ``.hs`` sources through
# the real ``.hs -> StgToMstg -> MstgOpt -> Target`` pipeline with
# identical CLI argv, byte-identical stdout, and a passing seeded-input
# canary (``scripts/run_canonical_multibackend.py``). Hand-emitted
# synthetic kernel corpora (``WasmGcLiveWasiEmitter``,
# ``LlvmPhaseBExpandedCorpus*``, ``ClrLiveKernelsTier*``,
# ``*LiveBenchCorpus*``) are NEVER head-to-head ``.hs``-compiler ratios:
# they are quarantined into ``snapshot["synthetic_kernel_archive"]`` and
# render as ``QUARANTINE_TEXT`` plus a clearly labeled archive section.
#
# Backward compatibility: payloads that carry NO provenance claim and NO
# synthetic-emitter fingerprints ingest on the legacy path (this keeps
# historical unit-test fixtures flowing). Any payload that DOES claim
# provenance is verified strictly and refused fail-closed (exit 2) when
# the claim is incomplete or mismatched. See Note [INV-TEST-004 gate].
# --------------------------------------------------------------------------

PROVENANCE_MODE_CANONICAL = "canonical-hs-pipeline"

QUARANTINE_TEXT = "n/a (pending canonical .hs compile \u2014 INV-TEST-004)"

QUARANTINE_SECTION_TITLE = (
    "Quarantined Synthetic-Kernel Archive (Non-Head-to-Head \u2014 INV-TEST-004)"
)

# Fingerprints of hand-emitted synthetic benchmark kernel corpora. Any
# ingest payload containing one of these markers is treated as a
# synthetic-kernel corpus and quarantined, never rendered head-to-head.
HAND_EMITTER_MARKERS: tuple[str, ...] = (
    "WasmGcLiveWasiEmitter",
    "LlvmPhaseBExpandedCorpus",
    "ClrLiveKernels",
    "LiveWasiEmitter",
    "LiveKernels",
    "ExpandedCorpus",
    "LiveBenchCorpus",
)

# Paired-cell stdout-identity digest pairs (INV-TEST-004). Receipt cells
# that pin per-side stdout digests must agree on both sides: a present
# but mismatched (or one-sided) digest pair is a refused pairing claim.
# Cells without any digest keys keep the legacy ``stdout_byte_identical``
# flag proof (producers predate digest pinning).
STDOUT_DIGEST_PAIRS: tuple[tuple[str, str], ...] = (
    ("native_stdout_sha256", "target_stdout_sha256"),
    ("native_stdout_digest", "target_stdout_digest"),
    ("native_stdout_hash", "target_stdout_hash"),
)

# Backends whose bench ingest passes through the provenance gate.
# GraalVM rides along with Temurin in ``--ingest-bench-json`` (JVM
# family) and is NOT gated here.
NON_JVM_PROVENANCE_BACKENDS: tuple[str, ...] = (
    "clr_net10",
    "clr_r2r",
    "clr_nativeaot",
    "llvm_phaseb",
    "wasmgc_wasmtime47",
)

# Flag names whose payloads carry non-JVM backend claims.
NON_JVM_BENCH_FLAGS: tuple[str, ...] = (
    "clr-bench",
    "clr-aot",
    "llvm",
    "wasm",
)

# Human backend labels for quarantined head-to-head rows.
_QUARANTINE_BACKEND_LABELS: dict[str, str] = {
    "clr_net10": "CoreCLR 10",
    "clr_r2r": "CoreCLR 10 R2R",
    "clr_nativeaot": "NativeAOT",
    "llvm_phaseb": "LLVM Phase B",
    "wasmgc_wasmtime47": "Wasmtime 47",
}

_SHA256_HEX_RE = re.compile(r"^[0-9a-f]{64}$")


def _sha256_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def canonical_manifest_hash(
    manifest_path: str | Path = SUITE_MANIFEST,
) -> str | None:
    """SHA-256 of the committed suite manifest file, else None."""
    try:
        return _sha256_bytes(Path(manifest_path).read_bytes())
    except OSError:
        return None


def canonical_source_hashes(
    suite_root: str | Path = ROOT / "benchmarks" / "suite",
    manifest_path: str | Path = SUITE_MANIFEST,
) -> dict[str, str]:
    """Map canonical cell/family keys to committed ``.hs`` SHA-256 hashes.

    Keys are ``"<family>:<variant>"`` plus the bare ``"<family>"`` id for
    every family declared in the suite manifest whose source file exists
    on disk (resolved via the family's ``bench.json`` ``source`` entry,
    defaulting to ``Main.hs``), plus the tier5/layer1 programs
    completing the 39-program suite under the same contract. Missing
    manifests, missing ``bench.json`` files, or missing sources yield
    no entry for that family (callers fail closed on unresolvable
    cells).
    """
    out: dict[str, str] = {}
    try:
        manifest = json.loads(Path(manifest_path).read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return out
    families = manifest.get("families")
    if not isinstance(families, list):
        return out
    root = Path(suite_root)
    for family in families:
        if not isinstance(family, dict):
            continue
        family_id = family.get("id")
        rel_path = family.get("path")
        if not family_id or not rel_path:
            continue
        bench_json = root / str(rel_path) / "bench.json"
        try:
            spec = json.loads(bench_json.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            continue
        source_name = spec.get("source", "Main.hs") if isinstance(
            spec, dict) else "Main.hs"
        source = bench_json.parent / str(source_name)
        try:
            digest = _sha256_bytes(source.read_bytes())
        except OSError:
            continue
        out[str(family_id)] = digest
        variants = spec.get("variants", ["default"]) if isinstance(
            spec, dict) else ["default"]
        if not isinstance(variants, list) or not variants:
            variants = ["default"]
        for variant in variants:
            out[f"{family_id}:{variant}"] = digest
    # The tier5/layer1 programs completing the 39-program suite
    # (Slot 9): same ``bench.json``/``source`` contract as manifest
    # families, keyed identically so the provenance gate verifies
    # tier5 paired cells against their committed ``.hs`` bytes.
    try:
        tier5_specs = sorted(
            (root / "tier5" / "layer1").glob("*/bench.json"))
    except OSError:
        tier5_specs = []
    for bench_json in tier5_specs:
        try:
            spec = json.loads(bench_json.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            continue
        if not isinstance(spec, dict):
            continue
        program_id = spec.get("id", bench_json.parent.name)
        if not program_id:
            continue
        source = bench_json.parent / str(spec.get("source", "Main.hs"))
        try:
            digest = _sha256_bytes(source.read_bytes())
        except OSError:
            continue
        out[str(program_id)] = digest
        variants = spec.get("variants", ["default"])
        if not isinstance(variants, list) or not variants:
            variants = ["default"]
        for variant in variants:
            out[f"{program_id}:{variant}"] = digest
    return out


def extract_ingest_provenance(payload: object) -> dict | None:
    """Return the provenance claim in a bench/NoFib payload, else None.

    Accepts a nested ``"provenance"`` object or the flat top-level keys
    (``provenance_mode`` / ``canonical_source_sha256`` / ``same_argv`` /
    ``stdout_byte_identical`` / ``seeded_canary_passed``). A present-but-
    empty claim returns ``{}`` (missing provenance, refused downstream);
    a payload with no provenance keys at all returns None (legacy path).
    """
    if not isinstance(payload, dict):
        return None
    nested = payload.get("provenance")
    if isinstance(nested, dict):
        return dict(nested)
    flat_keys = (
        "provenance_mode",
        "canonical_source_sha256",
        "same_argv",
        "stdout_byte_identical",
        "seeded_canary_passed",
    )
    if any(key in payload for key in flat_keys):
        return {key: payload[key] for key in flat_keys if key in payload}
    return None


def payload_has_synthetic_markers(payload: object) -> list[str]:
    """Hand-emitter fingerprints present in an ingest payload (sorted)."""
    try:
        blob = json.dumps(payload, sort_keys=True, default=str)
    except (TypeError, ValueError):
        blob = str(payload)
    return sorted({m for m in HAND_EMITTER_MARKERS if m in blob})


def _provenance_flag_ok(provenance: dict, flag: str) -> bool:
    return provenance.get(flag) is True


def verify_nonjvm_provenance(
    provenance: object,
    cell_ids: tuple[str, ...] | list[str] = (),
    suite_root: str | Path = ROOT / "benchmarks" / "suite",
    manifest_path: str | Path = SUITE_MANIFEST,
) -> tuple[bool, str]:
    """Verify a bench-payload provenance claim (fail-closed).

    Returns ``(True, reason)`` only when ``provenance_mode`` is
    ``canonical-hs-pipeline``, all three evidence flags are exactly
    True, and ``canonical_source_sha256`` cryptographically matches the
    committed suite sources: a dict claim is checked per ingested cell
    against the on-disk ``.hs`` hashes, a string claim must equal the
    manifest SHA-256 (suite-version binding). Anything else returns
    ``(False, "INV-TEST-004: ...")``.
    """
    if not isinstance(provenance, dict) or not provenance:
        return (
            False,
            "INV-TEST-004: missing provenance: non-JVM bench ingest "
            "must carry provenance_mode == "
            f"'{PROVENANCE_MODE_CANONICAL}' with per-cell "
            "canonical_source_sha256, same_argv, stdout_byte_identical, "
            "and seeded_canary_passed",
        )
    mode = provenance.get("provenance_mode")
    if mode != PROVENANCE_MODE_CANONICAL:
        return (
            False,
            f"INV-TEST-004: refusing provenance_mode {mode!r} "
            f"(want '{PROVENANCE_MODE_CANONICAL}')",
        )
    for flag in ("same_argv", "stdout_byte_identical",
                 "seeded_canary_passed"):
        if not _provenance_flag_ok(provenance, flag):
            return (
                False,
                f"INV-TEST-004: refusing: {flag} is not True "
                "(identical argv, byte-identical stdout, and a passing "
                "2-seed canary are required)",
            )
    claim = provenance.get("canonical_source_sha256")
    if claim is None or claim == "" or claim == {}:
        return (
            False,
            "INV-TEST-004: missing canonical_source_sha256: per-cell "
            ".hs hashes (dict) or the manifest SHA-256 (string) required",
        )
    if isinstance(claim, dict):
        expected = canonical_source_hashes(
            suite_root=suite_root, manifest_path=manifest_path)
        wanted = list(cell_ids) if cell_ids else sorted(claim)
        for cell_id in wanted:
            family = str(cell_id).split(":")[0]
            claimed = claim.get(str(cell_id), claim.get(family))
            if claimed is None:
                return (
                    False,
                    f"INV-TEST-004: no canonical_source_sha256 for "
                    f"ingested cell {cell_id!r}",
                )
            digest = expected.get(str(cell_id), expected.get(family))
            if digest is None:
                return (
                    False,
                    f"INV-TEST-004: cannot resolve canonical .hs for "
                    f"cell {cell_id!r}; refusing unpaired claim",
                )
            if str(claimed) != digest:
                return (
                    False,
                    f"INV-TEST-004: canonical_source_sha256 mismatch "
                    f"for cell {cell_id!r}",
                )
        return True, (
            "INV-TEST-004: canonical-hs-pipeline provenance verified "
            f"for {len(wanted)} cell(s)")
    manifest_hash = canonical_manifest_hash(manifest_path)
    if manifest_hash is None:
        return (
            False,
            "INV-TEST-004: cannot read suite manifest; refusing "
            "manifest-pinned provenance claim",
        )
    if str(claim) != manifest_hash:
        return (
            False,
            "INV-TEST-004: canonical_source_sha256 manifest mismatch: "
            "payload does not pin the committed benchmarks/suite",
        )
    return True, (
        "INV-TEST-004: canonical-hs-pipeline provenance verified "
        "(manifest pin)")


def verify_reused_native_provenance(
    payload: object,
    suite_root: str | Path = ROOT / "benchmarks" / "suite",
    manifest_path: str | Path = SUITE_MANIFEST,
) -> tuple[bool, str]:
    """Verify reused native denominators in a bench payload (fail-closed).

    A campaign summary whose cells carry ``native_reused_from`` claims
    ratios against denominators recorded by an earlier campaign. Such
    a payload must carry a canonical provenance claim that verifies
    exactly like ``verify_nonjvm_provenance`` for every reused cell:
    ``canonical-hs-pipeline`` mode, per-cell ``canonical_source_sha256``
    matching the committed ``.hs`` bytes, identical argv,
    byte-identical stdout, and a passing seeded canary; a provenance
    ``seed`` must also agree with ``environment.seed`` when both are
    recorded. Payloads with no reuse and no provenance claim keep the
    legacy ingest path (see Note [INV-TEST-004 gate]).
    """
    if isinstance(payload, dict):
        raw_cells = payload.get("cells")
    elif isinstance(payload, list):
        raw_cells = payload
    else:
        raw_cells = None
    reused_ids = [
        f"{c.get('benchmark')}:{c.get('variant')}"
        for c in (raw_cells or []) if isinstance(c, dict)
        and c.get("native_reused_from")
        and c.get("benchmark") and c.get("variant")
    ]
    provenance = extract_ingest_provenance(payload)
    if not reused_ids:
        return True, "INV-TEST-004: no reused native denominators"
    if provenance is None:
        return False, (
            "INV-TEST-004: refusing reused native denominators: "
            "cells carry native_reused_from but the payload carries "
            "no provenance claim (canonical_source_sha256, "
            "stdout_byte_identical, seeded_canary_passed required)")
    ok, reason = verify_nonjvm_provenance(
        provenance, reused_ids, suite_root=suite_root,
        manifest_path=manifest_path)
    if not ok:
        return False, ("INV-TEST-004: refusing reused native "
                       f"denominators: {reason}")
    prov_seed = provenance.get("seed") if isinstance(provenance, dict) \
        else None
    env = payload.get("environment") if isinstance(payload, dict) else None
    env_seed = env.get("seed") if isinstance(env, dict) else None
    if prov_seed is not None and env_seed is not None \
            and prov_seed != env_seed:
        return False, (
            "INV-TEST-004: refusing reused native denominators: "
            f"seed mismatch (provenance {prov_seed!r} != "
            f"environment {env_seed!r})")
    return True, (
        "INV-TEST-004: reused native denominators verified against "
        f"canonical .hs provenance for {len(reused_ids)} cell(s)")


def verify_nofib_provenance(provenance: object) -> tuple[bool, str]:
    """Verify a NoFib-payload provenance claim (fail-closed).

    NoFib sources live upstream (``nofib/**``), outside
    ``benchmarks/suite``: the claim must name
    ``canonical-hs-pipeline`` mode, carry all three evidence flags as
    exactly True, and bind sources via a non-empty
    ``canonical_source_sha256`` (per-benchmark dict of SHA-256 hex or a
    manifest/pin SHA-256 hex string). File-level verification happens in
    ``scripts/run_canonical_multibackend.py`` receipts.
    """
    if not isinstance(provenance, dict) or not provenance:
        return (
            False,
            "INV-TEST-004: missing provenance: non-JVM NoFib ingest "
            "must carry provenance_mode == "
            f"'{PROVENANCE_MODE_CANONICAL}' with canonical_source_sha256, "
            "same_argv, stdout_byte_identical, and seeded_canary_passed",
        )
    mode = provenance.get("provenance_mode")
    if mode != PROVENANCE_MODE_CANONICAL:
        return (
            False,
            f"INV-TEST-004: refusing NoFib provenance_mode {mode!r} "
            f"(want '{PROVENANCE_MODE_CANONICAL}')",
        )
    for flag in ("same_argv", "stdout_byte_identical",
                 "seeded_canary_passed"):
        if not _provenance_flag_ok(provenance, flag):
            return (
                False,
                f"INV-TEST-004: refusing NoFib ingest: {flag} is not True",
            )
    claim = provenance.get("canonical_source_sha256")
    if isinstance(claim, str):
        if not _SHA256_HEX_RE.match(claim):
            return (
                False,
                "INV-TEST-004: refusing NoFib ingest: "
                "canonical_source_sha256 must be SHA-256 hex",
            )
        return True, (
            "INV-TEST-004: canonical-hs-pipeline NoFib provenance "
            "verified (pin)")
    if isinstance(claim, dict) and claim:
        bad = [k for k, v in claim.items()
               if not (isinstance(v, str) and _SHA256_HEX_RE.match(v))]
        if bad:
            return (
                False,
                "INV-TEST-004: refusing NoFib ingest: non-SHA-256 "
                f"canonical_source_sha256 entries: {bad[:5]}",
            )
        return True, (
            "INV-TEST-004: canonical-hs-pipeline NoFib provenance "
            f"verified for {len(claim)} benchmark(s)")
    return (
        False,
        "INV-TEST-004: missing NoFib canonical_source_sha256: "
        "per-benchmark .hs hashes (dict) or a pin SHA-256 (string) required",
    )


def gate_nonjvm_bench_payload(
    payload: object,
    cell_ids: tuple[str, ...] | list[str] = (),
    suite_root: str | Path = ROOT / "benchmarks" / "suite",
    manifest_path: str | Path = SUITE_MANIFEST,
) -> tuple[str, str]:
    """Gate one non-JVM bench ingest payload.

    Returns ``(verdict, reason)`` with verdict one of ``"accept"``
    (verified canonical provenance), ``"accept-legacy"`` (no provenance
    claim and no synthetic fingerprints: historical/fixture path),
    ``"quarantine"`` (hand-emitted synthetic corpus: archive, never
    render head-to-head), or ``"refuse"`` (claimed provenance that
    fails verification: caller must exit non-zero fail-closed).
    """
    markers = payload_has_synthetic_markers(payload)
    if markers:
        return (
            "quarantine",
            "INV-TEST-004: hand-emitted synthetic corpus markers "
            f"{markers}: quarantined to synthetic_kernel_archive, never "
            "rendered in the head-to-head .hs-compiler table",
        )
    provenance = extract_ingest_provenance(payload)
    if provenance is None:
        return (
            "accept-legacy",
            "no provenance claim and no synthetic markers: legacy "
            "ingest path (canonical claims must still carry "
            "canonical-hs-pipeline provenance)",
        )
    ok, reason = verify_nonjvm_provenance(
        provenance, cell_ids,
        suite_root=suite_root, manifest_path=manifest_path)
    return ("accept", reason) if ok else ("refuse", reason)


def gate_nonjvm_nofib_payload(payload: object) -> tuple[str, str]:
    """Gate one non-JVM NoFib ingest payload (same verdicts as bench)."""
    markers = payload_has_synthetic_markers(payload)
    if markers:
        return (
            "quarantine",
            "INV-TEST-004: hand-emitted synthetic corpus markers "
            f"{markers}: quarantined to synthetic_kernel_archive, never "
            "rendered in the head-to-head .hs-compiler table",
        )
    provenance = extract_ingest_provenance(payload)
    if provenance is None:
        return (
            "accept-legacy",
            "no provenance claim and no synthetic markers: legacy "
            "NoFib ingest path",
        )
    ok, reason = verify_nofib_provenance(provenance)
    return ("accept", reason) if ok else ("refuse", reason)


def _quarantine_backend_cells(
    archive: dict,
    backend: str,
    warm: dict[str, dict[str, float]],
    cold: dict[str, dict[str, float]],
    reason: str,
    source: str,
) -> None:
    """Archive one backend's maps into ``synthetic_kernel_archive``.

    Per-cell maps ride along (``warm_cells`` / ``cold_cells``) so a
    later re-ingest of the same snapshot reseeds from the archive and
    merges instead of dropping earlier quarantined cells. Archived cells
    are informational only: they are NEVER copied into snapshot
    ``cells`` head-to-head keys.
    """
    slot = archive.setdefault(backend, {
        "warm": None,
        "cold": None,
        "warm_cells": {},
        "cold_cells": {},
        "resolved_cells": 0,
        "total_cells": EXPECTED_BACKEND_CELLS,
        "sources": [],
        "reasons": [],
    })
    if not isinstance(slot.get("warm_cells"), dict):
        slot["warm_cells"] = {}
    if not isinstance(slot.get("cold_cells"), dict):
        slot["cold_cells"] = {}
    if not isinstance(slot.get("sources"), list):
        slot["sources"] = []
    if not isinstance(slot.get("reasons"), list):
        slot["reasons"] = []
    slot["warm_cells"].update(warm)
    slot["cold_cells"].update(cold)
    merged_warm = dict(slot["warm_cells"])
    merged_cold = dict(slot["cold_cells"])
    summary = build_backend_summary(merged_warm, merged_cold)
    slot["warm"] = summary["warm"]
    slot["cold"] = summary["cold"]
    slot["resolved_cells"] = summary["resolved_cells"]
    slot["total_cells"] = summary["total_cells"]
    for src in [s for s in source.split(", ") if s]:
        if src not in slot["sources"]:
            slot["sources"].append(src)
    if reason and reason not in slot["reasons"]:
        slot["reasons"].append(reason)


def quarantine_slot_for_nofib(flag_name: str) -> str:
    """Archive slot for a quarantined non-JVM NoFib payload."""
    return {
        "--ingest-clr-nofib-json": "clr_nofib_summary",
        "--ingest-llvm-nofib-json": "llvm_phaseb_nofib_summary",
        "--ingest-wasm-nofib-json": "wasmgc_nofib_summary",
    }[flag_name]


# Per-cell backend keys: ``{backend}_{warm|cold}_{ratio,ms,native_ms}``.
# ``{backend}_warm_ratio`` mirrors the Temurin ``warm_ratio`` naming so
# tooltips and the head-to-head table read uniformly.
def _backend_cell_keys(backend: str) -> dict[str, str]:
    return {
        "warm_ratio": f"{backend}_warm_ratio",
        "warm_ms": f"{backend}_warm_ms",
        "warm_native_ms": f"{backend}_warm_native_ms",
        "cold_ratio": f"{backend}_cold_ratio",
        "cold_ms": f"{backend}_cold_ms",
        "cold_native_ms": f"{backend}_cold_native_ms",
    }


def normalize_backend_runtime(value: object) -> str | None:
    """Canonical backend id for a campaign ``runtime`` token, else None."""
    if not isinstance(value, str):
        return None
    token = value.strip().lower()
    for backend, aliases in _BACKEND_RUNTIME_ALIASES.items():
        if token in aliases:
            return backend
    return None


#: Canonical campaign receipts (``scripts/run_canonical_multibackend.py``,
#: ``scripts/run_canonical_multibackend_suite35.py``) mark a fully paired
#: warm cell with this status; only paired receipts carry a numeric
#: ``ratio_target_over_native``.
_CANONICAL_PAIRED_STATUS = "paired"

#: Max reason length persisted under
#: ``snapshot["cells"][cell_id]["backend_failures"][backend]["reason"]``.
_BACKEND_FAILURE_REASON_MAX = 240


def _canonical_cell_parts(entry: dict) -> tuple[str, str] | None:
    """``(cell_id, "warm")`` for canonical multibackend receipts, else None.

    Canonical campaign receipts carry ``benchmark`` / ``variant`` /
    ``target`` / ``status`` instead of the bench-harness ``mode`` /
    ``runtime`` / ``blocks`` triple; every receipt row is a single warm
    execution, so the kind is always ``"warm"``. Bench-harness rows
    (which always carry ``mode``) never match here.
    """
    if _bench_cell_parts(entry) is not None:
        return None
    benchmark = entry.get("benchmark")
    variant = entry.get("variant")
    if not benchmark or not variant:
        return None
    if not any(
        key in entry
        for key in ("target", "status", "ratio_target_over_native")
    ):
        return None
    return (f"{benchmark}:{variant}", "warm")


def _campaign_failure_info(entry: dict) -> dict[str, str]:
    """``{"status", "reason"}`` why-not record for a non-passing cell.

    Status prefers the runner ``status`` (canonical receipts), then the
    bench ``classification``, then ``verdict``. The reason is the first
    non-empty ``note`` / ``error`` / ``reason`` / ``blocker`` text with an
    ``exit_code`` suffix when present, truncated to
    ``_BACKEND_FAILURE_REASON_MAX`` chars. Non-string payloads are coerced
    with ``str()`` (never ``None``); HTML escaping happens at render time.
    """
    status = ""
    for key in ("status", "classification", "verdict"):
        value = entry.get(key)
        if isinstance(value, str) and value.strip():
            status = value.strip()
            break
    if not status:
        status = "failed"
    reason = ""
    for key in ("note", "error", "reason", "blocker"):
        value = entry.get(key)
        if value is None or isinstance(value, bool):
            continue
        text = value if isinstance(value, str) else str(value)
        if text.strip():
            reason = text.strip()
            break
    exit_code = entry.get("exit_code")
    if exit_code is not None and not isinstance(exit_code, bool):
        suffix = f"exit_code={exit_code}"
        reason = f"{reason} ({suffix})" if reason else suffix
    if len(reason) > _BACKEND_FAILURE_REASON_MAX:
        reason = reason[:_BACKEND_FAILURE_REASON_MAX].rstrip()
    return {"status": status, "reason": reason}


def backend_cells_to_map(
    cells: list[dict], backend: str
) -> dict[str, dict[str, float]]:
    """Reduce campaign cells to ``{cell_id: {native_ms, target_ms, ratio}}``.

    Same pairing rules as :func:`bench_cells_to_map` (``blocks >= 2``,
    positive ratio/means, bad classifications excluded) but keyed on the
    backend's canonical runtime aliases instead of ``"temurin"``. Output
    dicts carry generic ``native_ms`` / ``target_ms`` / ``ratio`` triples
    so callers can map them onto per-backend cell keys.

    Canonical multibackend receipts (``target`` / ``status`` /
    ``ratio_target_over_native`` instead of ``runtime`` / ``mode`` /
    ``blocks``) are accepted on the same path: ``status == "paired"``
    with finite positive means and ratio maps to a warm triple.
    """
    out: dict[str, dict[str, float]] = {}
    for entry in cells:
        if not isinstance(entry, dict):
            continue
        if (normalize_backend_runtime(
                entry.get("runtime") or entry.get("target")) != backend):
            continue
        parts = _bench_cell_parts(entry)
        canonical = False
        if parts is None:
            parts = _canonical_cell_parts(entry)
            if parts is None:
                continue
            canonical = True
        cell_id, kind = parts
        if _is_bad_classification(entry.get("classification")):
            continue
        if canonical:
            if entry.get("status") != _CANONICAL_PAIRED_STATUS:
                continue
            ratio = entry.get("ratio_target_over_native")
            if (not isinstance(ratio, (int, float))
                    or isinstance(ratio, bool)
                    or not math.isfinite(ratio)
                    or ratio <= 0):
                continue
            native_ms = entry.get("native_ms")
            target_ms = entry.get("target_ms")
            if (isinstance(native_ms, bool)
                    or isinstance(target_ms, bool)):
                continue
            try:
                native_ms = float(native_ms)  # type: ignore[arg-type]
                target_ms = float(target_ms)  # type: ignore[arg-type]
            except (TypeError, ValueError):
                continue
            if not (
                math.isfinite(native_ms)
                and math.isfinite(target_ms)
                and native_ms > 0
                and target_ms > 0
            ):
                continue
            out.setdefault(cell_id, {})["native_ms"] = native_ms
            out[cell_id]["target_ms"] = target_ms
            out[cell_id]["ratio"] = float(ratio)
            continue
        try:
            blocks = int(entry.get("blocks", 0) or 0)
        except (TypeError, ValueError):
            continue
        if blocks < 2:
            continue
        ratio = entry.get("ratio")
        if not isinstance(ratio, (int, float)) or not math.isfinite(ratio):
            continue
        if ratio <= 0:
            continue
        # Native + target means: accept ``jvm_mean_ns`` (JVM/CLR harness
        # naming) with ``target_mean_ns`` / ``clr_mean_ns`` / ``llvm_mean_ns``
        # fallbacks for future harnesses. Cold cells read geometric
        # means (see Note [Cold-E2E Page-Cache & Geomean
        # Consistency]); legacy payloads without geomean fields fall
        # back to the AM means.
        if kind == "cold":
            native_ns = _finite_pos_ns(
                entry.get("native_geomean_ns"))
            if native_ns is None:
                native_ns = _finite_pos_ns(
                    entry.get("native_mean_ns"))
            target_ns = _finite_pos_ns(entry.get("jvm_geomean_ns"))
            if target_ns is None:
                target_ns = entry.get("jvm_mean_ns")
                for fallback_key in (
                    "target_mean_ns", "clr_mean_ns", "llvm_mean_ns",
                ):
                    if target_ns is None and fallback_key in entry:
                        target_ns = entry.get(fallback_key)
                target_ns = _finite_pos_ns(target_ns)
            if native_ns is None or target_ns is None:
                continue
            native_ms = native_ns / 1e6
            target_ms = target_ns / 1e6
        else:
            try:
                native_ms = float(entry["native_mean_ns"]) / 1e6
            except (KeyError, TypeError, ValueError):
                continue
            target_ns = entry.get("jvm_mean_ns")
            for fallback_key in (
                "target_mean_ns", "clr_mean_ns", "llvm_mean_ns",
            ):
                if target_ns is None and fallback_key in entry:
                    target_ns = entry.get(fallback_key)
            try:
                target_ms = float(target_ns) / 1e6  # type: ignore[arg-type]
            except (TypeError, ValueError):
                continue
        if not (
            math.isfinite(native_ms)
            and math.isfinite(target_ms)
            and native_ms > 0
            and target_ms > 0
        ):
            continue
        if kind == "warm" and native_ms < 0.001 and (
            entry.get("native_reused_from")
            or cell_id == "bignum-arith-show:sentinel-t22671"
        ):
            continue
        key = "native_ms" if kind == "warm" else "native_cold_ms"
        out.setdefault(cell_id, {})[key] = native_ms
        out[cell_id]["target_ms" if kind == "warm" else "target_cold_ms"] = (
            target_ms
        )
        if kind == "warm":
            out[cell_id]["ratio"] = float(ratio)
        else:
            out[cell_id]["cold_ratio"] = float(ratio)
    return out


def canonical_receipt_cells(payload: object) -> list[dict]:
    """Cell records from a canonical multibackend receipt payload, else [].

    Detects the ``ghcjvm-canonical-multibackend-receipt-v1`` schema
    (``scripts/run_canonical_multibackend_suite35.py``); any other
    payload shape (campaign ``summary.json``, NoFib JSON, bare cell
    lists) yields no records so the legacy bench path is untouched.
    """
    if not isinstance(payload, dict):
        return []
    if payload.get("schema") != CANONICAL_RECEIPT_SCHEMA:
        return []
    cells = payload.get("cells")
    if not isinstance(cells, list):
        return []
    return [cell for cell in cells if isinstance(cell, dict)]


def _canonical_paired_proof_ok(
    cell: dict, expected_hashes: dict[str, str]
) -> tuple[bool, str]:
    """INV-TEST-004 per-cell proof check for a paired receipt record.

    Returns ``(True, reason)`` only when the record carries the exact
    proof bits (identical argv, byte-identical stdout, passing seeded
    canary) and its ``canonical_source_sha256`` cryptographically
    matches the committed suite ``.hs`` bytes. Anything else is an
    unverified pairing claim: the caller records a ``why-not`` gap
    instead of a ratio, so unverified cells can never pollute paired
    geomeans.
    """
    for flag in ("same_argv", "stdout_byte_identical",
                 "seeded_canary_passed"):
        if cell.get(flag) is not True:
            return False, (
                "INV-TEST-004: refusing unverified pairing claim: "
                f"{flag} is not True (identical argv, byte-identical "
                "stdout, and a passing seeded canary are required)"
            )
    digest = cell.get("canonical_source_sha256")
    if not isinstance(digest, str) or not _SHA256_HEX_RE.match(digest):
        return False, (
            "INV-TEST-004: refusing unverified pairing claim: "
            "canonical_source_sha256 is not SHA-256 hex"
        )
    for side in ("native_source_sha256", "target_source_sha256"):
        present = cell.get(side)
        if present is not None and present != digest:
            return False, (
                "INV-TEST-004: refusing unverified pairing claim: "
                f"{side} does not match canonical_source_sha256 "
                "(native and target must compile the identical .hs bytes)"
            )
    native_hash = cell.get("native_source_sha256")
    target_hash = cell.get("target_source_sha256")
    if (isinstance(native_hash, str) and isinstance(target_hash, str)
            and native_hash != target_hash):
        return False, (
            "INV-TEST-004: refusing unverified pairing claim: "
            "native_source_sha256 != target_source_sha256 (sides "
            "compiled different sources)"
        )
    seeds = cell.get("seeded_canary_seeds")
    if (not isinstance(seeds, list) or len(seeds) < 2
            or seeds[0] == seeds[1]):
        return False, (
            "INV-TEST-004: refusing unverified pairing claim: "
            "seeded_canary_seeds does not name two distinct seeds"
        )
    for native_key, target_key in STDOUT_DIGEST_PAIRS:
        native_stdout = cell.get(native_key)
        target_stdout = cell.get(target_key)
        if native_stdout is None and target_stdout is None:
            continue
        if native_stdout != target_stdout:
            return False, (
                "INV-TEST-004: refusing unverified pairing claim: "
                f"{native_key} != {target_key} (stdout digests "
                "differ between native and target)"
            )
    cell_id = f"{cell.get('benchmark')}:{cell.get('variant')}"
    expected = expected_hashes.get(
        cell_id, expected_hashes.get(str(cell.get("benchmark"))))
    if expected is None:
        return False, (
            "INV-TEST-004: cannot resolve canonical .hs for cell "
            f"{cell_id!r}; refusing unverified pairing claim"
        )
    if digest != expected:
        return False, (
            "INV-TEST-004: canonical_source_sha256 mismatch for cell "
            f"{cell_id!r}"
        )
    return True, "canonical-hs-pipeline per-cell proof verified"


def canonical_backend_cell_maps(
    cells: list[dict],
    backend: str,
    *,
    provenance_accepted: bool = True,
    expected_hashes: dict[str, str] | None = None,
) -> tuple[dict, dict, dict[str, set[str]], dict[str, dict[str, str]]]:
    """Split canonical receipt cells into warm/cold maps + failed + why-not.

    Only records whose ``target`` maps to *backend* participate
    (``clr`` -> ``clr_net10``, ``llvm-pb`` -> ``llvm_phaseb``,
    ``wasmgc`` -> ``wasmgc_wasmtime47``). ``paired`` records with
    complete per-cell INV-TEST-004 proof enter the warm map exactly
    like bench-paired cells; every other record (genuine gaps,
    timeouts, ``wasm-invoke-ok`` legs without a native denominator,
    and proof-incomplete ``paired`` claims, plus everything when the
    receipt-level provenance gate did not ``accept``) lands in
    ``failed`` with a structured ``why-not`` record
    (``{"status": ..., "reason": ...}``) carrying the exact receipt
    ``status`` + ``note``. Returned ``cold`` is always empty:
    canonical legs are single-mode means.
    """
    if expected_hashes is None:
        expected_hashes = canonical_source_hashes()
    warm: dict[str, dict[str, float]] = {}
    cold: dict[str, dict[str, float]] = {}
    failed: dict[str, set[str]] = {"warm": set(), "cold": set()}
    whynot: dict[str, dict[str, str]] = {}
    for cell in cells:
        if cell.get("target") is not None:
            # Fail closed on alias targets instead of silently dropping
            # the cell for every backend (exact COMPILER-VARIANTS keys).
            require_canonical_target(cell.get("target"))
        if _CANONICAL_TARGET_BACKENDS.get(cell.get("target")) != backend:
            continue
        benchmark = cell.get("benchmark")
        variant = cell.get("variant")
        if not benchmark or not variant:
            continue
        cell_id = f"{benchmark}:{variant}"
        status = cell.get("status")
        note = cell.get("note")
        reason = (note if isinstance(note, str) and note.strip()
                  else f"{status or 'unknown'} (no note recorded)")
        status_text = (status if isinstance(status, str) and status
                       else "unknown")
        if status == "paired" and provenance_accepted:
            ok, proof_reason = _canonical_paired_proof_ok(
                cell, expected_hashes)
            ratio = (_finite_cell_number(
                cell.get("ratio_target_over_native")) if ok else None)
            native_ms = (_finite_cell_number(cell.get("native_ms"))
                         if ok else None)
            target_ms = (_finite_cell_number(cell.get("target_ms"))
                         if ok else None)
            if (ok and (ratio is None or native_ms is None
                        or target_ms is None or ratio <= 0
                        or native_ms <= 0 or target_ms <= 0)):
                ok = False
                proof_reason = (
                    "INV-TEST-004: refusing unverified pairing claim: "
                    "missing or non-positive "
                    "ratio_target_over_native/native_ms/target_ms; "
                    "no ratio recorded")
            if ok:
                assert ratio is not None and native_ms is not None \
                    and target_ms is not None
                warm[cell_id] = {
                    "native_ms": native_ms,
                    "target_ms": target_ms,
                    "ratio": ratio,
                }
                continue
            failed["warm"].add(cell_id)
            whynot[cell_id] = {
                "status": "unverified-pairing-claim",
                "reason": f"{proof_reason}; original note: {reason}",
            }
            continue
        if status == "paired":
            failed["warm"].add(cell_id)
            whynot[cell_id] = {
                "status": "unverified-pairing-claim",
                "reason": (
                    "INV-TEST-004: pairing claim without accepted "
                    "receipt-level provenance; no ratio recorded. "
                    f"original note: {reason}"),
            }
            continue
        failed["warm"].add(cell_id)
        whynot[cell_id] = {"status": status_text, "reason": reason}
    return warm, cold, failed, whynot


def backend_why_not(entry: object, backend: str) -> dict | None:
    """Structured gap record for *backend* on a snapshot cell, else None."""
    if not isinstance(entry, dict):
        return None
    why = entry.get(f"{backend}_why_not")
    if isinstance(why, dict):
        return why
    failures = entry.get("backend_failures")
    if isinstance(failures, dict):
        rec = failures.get(backend)
        if isinstance(rec, dict):
            return rec
    return None


def why_not_tooltip(why: dict) -> str:
    """Single-line ``why-not`` tooltip text for a gap record."""
    status = why.get("status", "unknown")
    reason = why.get("reason", "")
    return " ".join(
        f"why-not: {status}: {reason}".split())


def backend_failed_cell_ids(
    cells: list[dict], backend: str
) -> dict[str, set[str]]:
    """Cell ids attempted for *backend* but carrying no usable measurement.

    Covers both bench-harness rows (``runtime`` / ``mode`` / ``blocks``)
    and canonical multibackend receipts (``target`` / ``status``); any
    attempted row that contributes no ratio to
    :func:`backend_cells_to_map` lands in the matching kind bucket.
    """
    failed: dict[str, set[str]] = {"warm": set(), "cold": set()}
    accepted = backend_cells_to_map(cells, backend=backend)
    for entry in cells:
        if not isinstance(entry, dict):
            continue
        if (normalize_backend_runtime(
                entry.get("runtime") or entry.get("target")) != backend):
            continue
        parts = _bench_cell_parts(entry)
        if parts is None:
            parts = _canonical_cell_parts(entry)
        if parts is None:
            continue
        cell_id, kind = parts
        present = (
            ("ratio" in accepted.get(cell_id, {}))
            if kind == "warm"
            else ("cold_ratio" in accepted.get(cell_id, {}))
        )
        if not present:
            failed[kind].add(cell_id)
    return failed


def backend_failure_records(
    cells: list[dict], backend: str
) -> dict[str, dict[str, dict[str, str]]]:
    """Per-cell why-not records for *backend* failed/unresolved cells.

    Mirrors :func:`backend_failed_cell_ids` (same backend matching and
    accepted-set semantics across bench-harness and canonical receipt
    shapes) but returns ``{"warm": {cell_id: {"status", "reason"}}, ...}``
    so ingest can persist exact failure reasons under
    ``snapshot["cells"][cell_id]["backend_failures"][backend]``.
    """
    accepted = backend_cells_to_map(cells, backend=backend)
    records: dict[str, dict[str, dict[str, str]]] = {"warm": {}, "cold": {}}
    for entry in cells:
        if not isinstance(entry, dict):
            continue
        if (normalize_backend_runtime(
                entry.get("runtime") or entry.get("target")) != backend):
            continue
        parts = _bench_cell_parts(entry)
        if parts is None:
            parts = _canonical_cell_parts(entry)
        if parts is None:
            continue
        cell_id, kind = parts
        present = (
            ("ratio" in accepted.get(cell_id, {}))
            if kind == "warm"
            else ("cold_ratio" in accepted.get(cell_id, {}))
        )
        if not present and cell_id not in records[kind]:
            records[kind][cell_id] = _campaign_failure_info(entry)
    return records


def _summarize_backend_ratios(
    ratios: list[float], resolved: int, total: int
) -> dict[str, float | int | None]:
    stats = summarize_ratios(ratios)
    return {
        "paired_cells": stats["count"],
        "resolved_cells": resolved,
        "total_cells": total,
        "geomean_ratio": stats["geomean"],
        "log10_geomean_ratio": stats["log10_geomean"],
        "median_ratio": stats["median"],
        "min_ratio": stats["min"],
        "max_ratio": stats["max"],
    }


def build_backend_summary(
    warm: dict[str, dict[str, float]],
    cold: dict[str, dict[str, float]],
    total_cells: int = EXPECTED_BACKEND_CELLS,
) -> dict[str, dict[str, float | int | None]]:
    """Per-backend warm/cold summaries from split backend maps.

    Both maps use the normalized ``ratio`` / ``target_ms`` / ``native_ms``
    triple produced by :func:`_split_backend_map` (and
    :func:`_snapshot_backend_warm_cold`).
    """
    warm_ratios = [float(v["ratio"]) for v in warm.values() if "ratio" in v]
    cold_ratios = [float(v["ratio"]) for v in cold.values() if "ratio" in v]
    resolved = len(set(warm) | set(cold))
    return {
        "warm": _summarize_backend_ratios(warm_ratios, len(warm), total_cells),
        "cold": _summarize_backend_ratios(cold_ratios, len(cold), total_cells),
        "resolved_cells": resolved,
        "total_cells": total_cells,
    }


def snapshot_has_multibackend(snapshot: dict) -> bool:
    """True when a snapshot carries any CLR/LLVM backend or NoFib data.

    GraalVM-only histories stay on the legacy JVM layout: GraalVM is a
    JVM-family backend, so its presence alone never triggers the
    multi-backend pills or head-to-head table. A quarantined
    synthetic-kernel archive also counts (INV-TEST-004): the quarantine
    section must render even when no verified backend data remains.
    """
    for key in ("clr_net10_warm", "clr_net10_cold", "clr_r2r_cold",
                "clr_nativeaot_warm", "clr_nativeaot_cold",
                "llvm_phaseb_warm", "llvm_phaseb_cold",
                "wasmgc_wasmtime47_warm", "wasmgc_wasmtime47_cold"):
        if isinstance(snapshot.get(key), dict):
            return True
    for key in BACKEND_NOFIB_KEYS:
        if isinstance(snapshot.get(key), dict):
            return True
    archive = snapshot.get("synthetic_kernel_archive")
    if isinstance(archive, dict) and archive:
        return True
    cells = snapshot.get("cells") or {}
    if isinstance(cells, dict):
        for entry in cells.values():
            if not isinstance(entry, dict):
                continue
            for backend in ("clr_net10", "clr_r2r", "clr_nativeaot",
                            "llvm_phaseb", "wasmgc_wasmtime47"):
                keys = _backend_cell_keys(backend)
                if (entry.get(keys["warm_ratio"]) is not None
                        or entry.get(keys["cold_ratio"]) is not None):
                    return True
    return False


def history_has_multibackend(history: dict) -> bool:
    """True when any snapshot carries CLR/LLVM/WasmGC backend data."""
    for snap in history.get("snapshots", []) or []:
        if isinstance(snap, dict) and snapshot_has_multibackend(snap):
            return True
    return False


def backend_warm_ratios(
    cells: dict[str, dict], backend: str
) -> dict[str, float]:
    """Resolved warm ratios for *backend* (``temurin`` uses legacy keys)."""
    out: dict[str, float] = {}
    if backend == "temurin":
        ratio_key = "warm_ratio"
    else:
        ratio_key = _backend_cell_keys(backend)["warm_ratio"]
    for cell_id, entry in cells.items():
        if not isinstance(entry, dict):
            continue
        ratio = entry.get(ratio_key)
        if (isinstance(ratio, (int, float)) and not isinstance(ratio, bool)
                and math.isfinite(ratio) and ratio > 0):
            out[cell_id] = float(ratio)
    return out


def matched_head_to_head(
    cells: dict[str, dict],
    backends: tuple[str, ...] = ("temurin", "graalvm", "clr_net10",
                                 "clr_nativeaot", "llvm_phaseb",
                                 "wasmgc_wasmtime47"),
) -> dict[str, dict[str, float | int | None]]:
    """Head-to-head geomeans over the exact cell intersection.

    Only backends with >= 1 resolved warm cell participate. ``intersection``
    is the set of cells present on every participating backend; each
    backend's ``matched_geomean`` is the geomean over that intersection
    (``None`` when the intersection is empty). ``overall_geomean`` covers
    each backend's own resolved cells.
    """
    resolved: dict[str, dict[str, float]] = {}
    for backend in backends:
        ratios = backend_warm_ratios(cells, backend)
        if ratios:
            resolved[backend] = ratios
    if not resolved:
        return {}
    common: set[str] | None = None
    for ratios in resolved.values():
        common = set(ratios) if common is None else (common & set(ratios))
    common = common or set()
    result: dict[str, dict[str, float | int | None]] = {}
    for backend, ratios in resolved.items():
        overall = safe_geomean(list(ratios.values()))
        matched_vals = [ratios[c] for c in common]
        matched = safe_geomean(matched_vals) if matched_vals else None
        result[backend] = {
            "overall_geomean": overall,
            "matched_geomean": matched,
            "matched_cells": len(common),
            "resolved_cells": len(ratios),
        }
    return result


# Canonical dashboard variants (Phase-2 parity): the JVM pair plus every
# provenance-gated non-JVM backend. ``validate_dashboard_consistency``
# refuses a history in which a required variant never appears.
CANONICAL_DASHBOARD_VARIANTS: tuple[str, ...] = (
    "temurin",
    "graalvm",
    "clr_net10",
    "clr_r2r",
    "clr_nativeaot",
    "llvm_phaseb",
    "wasmgc_wasmtime47",
)

_NOFIB_SUMMARY_SLOTS: tuple[str, ...] = (
    "nofib_summary",
    "graal_nofib_summary",
    "nofib_norm_summary",
    "nofib_slow_summary",
    "graal_nofib_norm_summary",
    "graal_nofib_slow_summary",
    "clr_nofib_summary",
    "llvm_phaseb_nofib_summary",
    "wasmgc_nofib_summary",
)

# Value keys whose text must never mark live panel data as stubbed,
# probed, or hand-emitted (INV-TEST-004). The quarantined
# ``synthetic_kernel_archive`` subtree is exempt: it is preserved
# history, never a live claim.
_STUB_PROBE_MARKER_KEYS = frozenset(
    {"source", "origin", "provenance_mode", "method", "kind", "via",
     "generator"})
_STUB_PROBE_TOKENS = (
    "stub", "probe", "synthetic", "hand-emitted", "hand_emitted",
    "placeholder", "fabricated",
)


def _panel_positive(value: object) -> float | None:
    """Finite positive float for *value*, else None (bools excluded)."""
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        return None
    return float(value) if math.isfinite(value) and value > 0 else None


def _check_panel_geomean(
    recorded: object, calc: float | None, label: str, rel_tol: float
) -> None:
    """Refuse when a recorded panel geomean disagrees with its cells."""
    rec = _panel_positive(recorded)
    if recorded is not None and rec is None:
        raise ValueError(
            f"perf_dashboard: {label}: recorded geomean {recorded!r} "
            "is not a finite positive number (stubbed probe number)")
    if rec is None and calc is None:
        return
    if rec is None or calc is None:
        raise ValueError(
            f"perf_dashboard: {label}: panel inconsistency: recorded "
            f"geomean={rec!r} but recomputed from cells={calc!r} "
            "(missing cells or fabricated aggregate)")
    if abs(rec - calc) > rel_tol * calc:
        raise ValueError(
            f"perf_dashboard: {label}: cross-panel geomean mismatch: "
            f"recorded {rec!r} != recomputed {calc!r} "
            f"(rel_tol={rel_tol})")


def _scan_stub_probe_markers(node: object, label: str) -> None:
    """Refuse live data carrying stub/probe/synthetic markers."""
    stack: list[tuple[object, str]] = [(node, label)]
    while stack:
        cur, path = stack.pop()
        if isinstance(cur, dict):
            for key, val in cur.items():
                if key == "synthetic_kernel_archive":
                    continue
                if isinstance(key, str) and key.lower() in (
                        "stub", "stubbed", "is_stub", "synthetic"):
                    if val:
                        raise ValueError(
                            f"perf_dashboard: {path}: stubbed/synthetic "
                            f"marker {key!r}={val!r} in live panel data")
                if (isinstance(key, str)
                        and key.lower() in _STUB_PROBE_MARKER_KEYS
                        and isinstance(val, str)):
                    low = val.lower()
                    for token in _STUB_PROBE_TOKENS:
                        if token in low:
                            raise ValueError(
                                f"perf_dashboard: {path}.{key}: stubbed "
                                f"probe number refused: {val!r} "
                                f"contains {token!r}")
                stack.append((val, f"{path}.{key}"))
        elif isinstance(cur, list):
            stack.extend((v, path) for v in cur)


def _backend_panel_ratios(
    cells: dict, backend: str, kind: str
) -> list[float]:
    """Positive per-cell ratios for *backend*/*kind* (``warm``/``cold``)."""
    if backend == "temurin":
        ratio_key = f"{kind}_ratio"
    else:
        ratio_key = _backend_cell_keys(backend)[f"{kind}_ratio"]
    out: list[float] = []
    for entry in cells.values():
        if isinstance(entry, dict):
            val = _panel_positive(entry.get(ratio_key))
            if val is not None:
                out.append(val)
    return out


def validate_dashboard_consistency(
    history: dict,
    *,
    required_variants: tuple[str, ...] = ("temurin", "graalvm"),
    tier_map: dict[str, str] | None = None,
    rel_tol: float = 1e-6,
) -> dict:
    """Fail closed unless every dashboard panel agrees with its cells.

    Cross-panel check (Phase-2 parity): for each snapshot the recorded
    suite warm/cold geomeans, per-backend ``<backend>_warm/_cold``
    geomeans, every NoFib slot's overall/category/inner geomeans, the
    ``log10`` companions, and (with *tier_map*) tier geomeans must all
    recompute from the underlying per-cell ratios within *rel_tol*.
    A recorded geomean with no supporting cells (or vice versa) is a
    fabricated/stubbed probe number and is refused, as is any live
    cell carrying a stub/probe/synthetic marker. Finally every
    *required_variants* entry must appear on at least one snapshot.
    Returns ``{"snapshots_checked", "panels_checked",
    "variants_present"}``.
    """
    if not isinstance(history, dict) or not isinstance(
            history.get("snapshots"), list):
        raise ValueError(
            "perf_dashboard: history must be an object with a "
            "'snapshots' list")
    unknown = [v for v in required_variants
               if v not in CANONICAL_DASHBOARD_VARIANTS]
    if unknown:
        raise ValueError(
            f"perf_dashboard: unknown canonical variant(s) {unknown!r} "
            f"(expected subset of {CANONICAL_DASHBOARD_VARIANTS!r})")
    panels = 0
    present: set[str] = set()
    snapshots = history["snapshots"]
    for snap in snapshots:
        if not isinstance(snap, dict):
            raise ValueError("perf_dashboard: snapshot must be an object")
        sid = str(snap.get("id", "<unknown>"))
        _scan_stub_probe_markers(snap, sid)
        cells = snap.get("cells") or {}
        if not isinstance(cells, dict):
            raise ValueError(f"perf_dashboard: {sid}: cells not an object")
        suite = snap.get("suite_summary") or {}
        if not isinstance(suite, dict):
            raise ValueError(f"perf_dashboard: {sid}: bad suite_summary")
        for kind, rec_key, log_key in (
                ("warm", "geomean_warm_ratio", "log10_geomean_warm_ratio"),
                ("cold", "geomean_cold_ratio", "log10_geomean_cold_ratio")):
            calc = safe_geomean(_backend_panel_ratios(cells, "temurin", kind))
            _check_panel_geomean(suite.get(rec_key), calc,
                                 f"{sid} suite {kind}", rel_tol)
            panels += 1
            rec = _panel_positive(suite.get(rec_key))
            if rec is not None and kind == "warm":
                present.add("temurin")
            if rec is not None and suite.get(log_key) is not None:
                want = math.log10(rec)
                got = suite.get(log_key)
                if (not isinstance(got, (int, float))
                        or isinstance(got, bool)
                        or not math.isfinite(got)
                        or abs(float(got) - want) > 1e-6 + rel_tol * abs(want)):
                    raise ValueError(
                        f"perf_dashboard: {sid} suite {kind}: log10 "
                        f"panel {got!r} != log10(geomean) {want!r}")
        if tier_map is not None and isinstance(
                snap.get("tier_geomeans"), dict):
            for kind in ("warm", "cold"):
                recorded_tiers = snap["tier_geomeans"].get(kind) or {}
                calc_tiers = tier_geomeans(cells, tier_map, f"{kind}_ratio")
                for tier in sorted(set(recorded_tiers) | set(calc_tiers)):
                    _check_panel_geomean(
                        recorded_tiers.get(tier), calc_tiers.get(tier),
                        f"{sid} tier {kind}/{tier}", rel_tol)
                    panels += 1
        for backend in CANONICAL_DASHBOARD_VARIANTS:
            for kind in ("warm", "cold"):
                slot = f"{backend}_{kind}"
                summary = snap.get(slot)
                ratios = _backend_panel_ratios(cells, backend, kind)
                if ratios:
                    present.add(backend)
                if not isinstance(summary, dict):
                    continue
                _check_panel_geomean(
                    summary.get("geomean_ratio"), safe_geomean(ratios),
                    f"{sid} {slot}", rel_tol)
                panels += 1
        for slot in _NOFIB_SUMMARY_SLOTS:
            summary = snap.get(slot)
            if not isinstance(summary, dict):
                continue
            benchmarks = summary.get("benchmarks") or {}
            if not isinstance(benchmarks, dict):
                raise ValueError(f"perf_dashboard: {sid} {slot}: bad "
                                 "benchmarks")
            ratios, inner, cats = [], [], {}
            for rec_b in benchmarks.values():
                if not isinstance(rec_b, dict):
                    continue
                val = _panel_positive(rec_b.get("ratio"))
                if val is None:
                    continue
                ratios.append(val)
                cats.setdefault(str(rec_b.get("category", "unknown")),
                                []).append(val)
                ival = _panel_positive(rec_b.get("inner_ratio_jvm_native"))
                if ival is not None:
                    inner.append(ival)
            _check_panel_geomean(summary.get("geomean_ratio"),
                                 safe_geomean(ratios),
                                 f"{sid} {slot}", rel_tol)
            _check_panel_geomean(summary.get("inner_geomean_ratio"),
                                 safe_geomean(inner),
                                 f"{sid} {slot} inner", rel_tol)
            recorded_cats = summary.get("category_geomeans") or {}
            for cat in sorted(set(recorded_cats) | set(cats)):
                _check_panel_geomean(
                    recorded_cats.get(cat), safe_geomean(cats.get(cat, [])),
                    f"{sid} {slot} category {cat}", rel_tol)
                panels += 1
            panels += 2
            if ratios:
                present.add("graalvm" if slot.startswith("graal")
                            else "temurin")
    missing = [v for v in required_variants if v not in present]
    if missing:
        raise ValueError(
            f"perf_dashboard: missing canonical variant(s) {missing!r}: "
            f"no snapshot carries live {required_variants!r} cells "
            f"(present: {sorted(present)!r})")
    return {"snapshots_checked": len(snapshots), "panels_checked": panels,
            "variants_present": sorted(present)}


def attach_clr_nofib(
    snapshot: dict,
    nofib_data: dict,
    allow_cross_host: bool = False,
) -> dict:
    """Attach a ``clr_nofib_summary`` built only from byte-identical passes."""
    if not isinstance(nofib_data, dict):
        raise ValueError("perf_dashboard: nofib JSON must be an object")
    if not allow_cross_host:
        nofib_host = _extract_nofib_host(nofib_data)
        snap_host = snapshot.get("host")
        if (nofib_host is not None and isinstance(snap_host, str)
                and snap_host and nofib_host != snap_host):
            raise ValueError(
                "perf_dashboard: refusing cross-host NoFib ingest: nofib "
                f"host {nofib_host!r} != snapshot host {snap_host!r} "
                "(pass --allow-cross-host to override)"
            )
    snapshot["clr_nofib_summary"] = _build_nofib_summary(nofib_data)
    return snapshot


def attach_llvm_nofib(
    snapshot: dict,
    nofib_data: dict,
    allow_cross_host: bool = False,
) -> dict:
    """Attach ``llvm_phaseb_nofib_summary`` from byte-identical passes."""
    if not isinstance(nofib_data, dict):
        raise ValueError("perf_dashboard: nofib JSON must be an object")
    if not allow_cross_host:
        nofib_host = _extract_nofib_host(nofib_data)
        snap_host = snapshot.get("host")
        if (nofib_host is not None and isinstance(snap_host, str)
                and snap_host and nofib_host != snap_host):
            raise ValueError(
                "perf_dashboard: refusing cross-host NoFib ingest: nofib "
                f"host {nofib_host!r} != snapshot host {snap_host!r} "
                "(pass --allow-cross-host to override)"
            )
    snapshot["llvm_phaseb_nofib_summary"] = _build_nofib_summary(nofib_data)
    return snapshot


def attach_wasmgc_nofib(
    snapshot: dict,
    nofib_data: dict,
    allow_cross_host: bool = False,
) -> dict:
    """Attach ``wasmgc_nofib_summary`` from byte-identical passes."""
    if not isinstance(nofib_data, dict):
        raise ValueError("perf_dashboard: nofib JSON must be an object")
    if not allow_cross_host:
        nofib_host = _extract_nofib_host(nofib_data)
        snap_host = snapshot.get("host")
        if (nofib_host is not None and isinstance(snap_host, str)
                and snap_host and nofib_host != snap_host):
            raise ValueError(
                "perf_dashboard: refusing cross-host NoFib ingest: nofib "
                f"host {nofib_host!r} != snapshot host {snap_host!r} "
                "(pass --allow-cross-host to override)"
            )
    snapshot["wasmgc_nofib_summary"] = _build_nofib_summary(nofib_data)
    return snapshot


# --------------------------------------------------------------------------
# Isolated & feature-toggle A/B experiments (scripts/perf_dashboard.py)
# --------------------------------------------------------------------------

# Verdicts for standalone A/B experiments. Rendered as a bold tag in
# Markdown and a color-coded badge in HTML.
AB_VERDICTS = ("promote", "opt-in", "reject", "pending")

# Concrete architectural triggers for when an isolated A/B verdict should be
# revisited as MSTG -> MSTG passes, cross-JAR specialization, and runtime-private
# RTS representations evolve. An explicit non-empty ``entry["reconsider_when"]``
# in ``perf-history.json`` (or ``--ab-reconsider-when``) overrides this map.
AB_RECONSIDER_TRIGGERS: dict[str, str] = {
    "iso-01-scalar-return-abi": (
        "Single-scalar static returns promoted via Wave 23 `$unboxed`; "
        "reconsider multi-slot / unboxed-sum returns in Wave 30 (`-O2` "
        "cross-JAR unfoldings) and Wave 33 (Valhalla `value class` carriers)."
    ),
    "iso-02a-bounded-direct-tail": (
        "Promoted to default (Wave 22A); re-tune `tailBudget=24` only if "
        "`JstgOpt` `LambdaLiftPass` + `$jvmDirect` materially alters "
        "residual cross-function call depth."
    ),
    "iso-02b-immediate-return-cont": (
        "Reconsider after Wave 28–29 `JstgOpt` passes shrink caller bytecode, "
        "scoped strictly to tiny leaf scrutinees that stay below HotSpot C2 "
        "inline budgets."
    ),
    "iso-03a-single-entry-thunk": (
        "Promoted to default (Wave 22A); revisit only if GHC demand / "
        "one-shot cardinality metadata changes."
    ),
    "iso-03b-selector-thunk": (
        "Promoted to default (Wave 22A); revisit only if runtime-private "
        "`Closure` / `Con` field layout changes (`INV-COMP-005`)."
    ),
    "iso-04a-manifest-condy": (
        "Promoted into Wave 22B manifest-paired statics; reconsider bulk "
        "cross-module `CONSTANT_Dynamic` only with hot-edge filtering "
        "(avoiding Wave 23's 503k constant-pool cold tax)."
    ),
    "iso-04b-caf-bootstrap": (
        "Reconsider only if multi-module CLI/server workloads show `CafEntry` "
        "lookup hotness after Wave 30 cross-module specialization."
    ),
    "iso-05-sealed-flat-pap": (
        "Promoted to default (Wave 26A); revisit flat-arity shapes only if "
        ">4-arg curried hot loops remain after Wave 30 specialization."
    ),
    "iso-06-tmc": (
        "Reconsider as an `opt :: MSTG -> MSTG` `TmcLoop` pass after "
        "`LambdaLiftPass` + `$jvmDirect` for strict-spine / non-fusable list "
        "builders (`++`, `mapAccumL`)."
    ),
    "iso-07a-top-stack-cache": (
        "Do not reconsider: structurally superseded as `JstgOpt` + "
        "`ShadowFrameLowering` + `$jvmDirect` keep live loop state in real "
        "JVM locals instead of `Fiber.rs`."
    ),
    "iso-07b-coalesced-stack-nulling": (
        "Do not reconsider: hot loops bypass `Fiber.rs` pushes via "
        "`$pureRec`/`$jvmDirect`, leaving `rsHighWater` tracking pure "
        "overhead on remaining frames."
    ),
    "iso-07c-generational-zgc": (
        "Reconsider as default for allocation-heavy Tier-4 / `nofib/real` / "
        "server profiles once Wave 28–29 fusion & scalar passes strip "
        "short-lived boxing churn."
    ),
    "iso-08-eval-bootstrap-pic": (
        "Reconsider only with compile-time monomorphic force-site proof "
        "(Wave 30 cross-module demand/type analysis); polymorphic `MethodHandle` "
        "PICs blow C2/Graal inline budgets."
    ),
    "iso-09-loader-condy-specialize": (
        "Class-load rewriting superseded by static manifest pairing (Wave 22B); "
        "reconsider build/link-time cross-JAR specialization in Wave 30 so "
        "cold start and `-XX:AOTCache` stay intact."
    ),
    "iso-10-trace-jit": (
        "Do not reconsider on HotSpot/GraalVM: `JstgOpt` + `$pureRec`/"
        "`$jvmDirect` lower hot paths to C2/Graal method-JIT register loops, "
        "shrinking `Dispatcher` traffic every wave."
    ),
    "w18-frontend-cotune-shootout": (
        "Promoted to default across boot-archive, `SourceDriver`, and "
        "`FullBackendDriver` (Waves 25 & 28D); re-audit individual GHC flags "
        "during Wave 30 `-O2` sweep."
    ),
    "w22b-pre-loader-fix": (
        "Historical pre-fix checkpoint: `Loader.check` double decode fixed "
        "in `c070ac0b5` and merged into Wave 22B/24 baseline."
    ),
    "w22b-w23-sdirect-gate2": (
        "Promoted with Wave 24 (`$jvmDirect`) in `2d9f81366`; reconsider "
        "`LinkerCondyBootstrap` only for profiled hot cross-JAR edges in "
        "Wave 30."
    ),
    "w23-unboxed-gate2": (
        "Promoted in `2d9f81366`, with local `LetRec` `$wgo` blocker lifted "
        "by Wave 28B `LambdaLiftPass`; reconsider multi-slot unboxed returns "
        "in Wave 30 / Wave 33."
    ),
    "iso-w41-01": (
        "Pending Wave 41 A/B (`-fstingy-selector-peek`): re-evaluate when "
        "`JstgOpt` selector-thunk shapes or `Con` carrier layout changes; "
        "promote only on `Thunk$Selector` alloc + `enterForCaseReturn` wins "
        "with zero eager `RecSelError`."
    ),
    "iso-w41-02": (
        "Pending Wave 41 A/B (`-funboxed-scalar-thunks`): re-evaluate when "
        "scalar-thunk demand slips or `Thunk` carrier layout changes; "
        "promote only on box-alloc + G1GC card-mark wins with bit-identical "
        "`Con` box-on-demand."
    ),
    "iso-w41-03": (
        "Pending Wave 41 A/B (`-fcondy-cross-module`): re-evaluate when "
        "cross-module hot-edge mix or constant-pool budgets change; "
        "promote only with `<= 256` condy entries/class and `-XX:AOTCache` "
        "clean cold start."
    ),
    "iso-w41-04": (
        "Pending Wave 41 A/B (`-flazy-spill-window`): re-evaluate when "
        "`Fiber` reserve/push traffic or `Capability` staging depth changes; "
        "promote only on `Fiber`-self drops with top-down `0..depth-1` "
        "materialization intact."
    ),
    "iso-w41-05": (
        "Pending Wave 41 A/B (`-fgrin-eval-devirt`): re-evaluate when "
        "closed-world points-to sets or force-site polymorphism changes; "
        "promote only on static-dispatch wins with full claim/publish "
        "memoization and the `DEFAULT_SLOW` fallback retained."
    ),
    "iso-w41-06": (
        "Pending Wave 41 A/B (`-fdemand-producer-clone`): re-evaluate when "
        "caller demand summaries or `MstgOptGeneral` cloning budgets change; "
        "promote only on field-thunk-allocation wins under proven "
        "all-continuation strict demand."
    ),
    "iso-w41-07": (
        "Pending Wave 41 A/B (`-foptimistic-eval-v2`): re-evaluate when "
        "dynamic-totality mix or `SpeculativeEvalBootstrap` fault rates "
        "change; promote only on hot-eager wins with allocate-only "
        "fallbacks and batched `syncAll` flips."
    ),
}

_DEFAULT_AB_RECONSIDER_BY_VERDICT: dict[str, str] = {
    "pending": (
        "Awaiting first paired `ABBA` measurement (Temurin 25 + GraalVM 25); "
        "triggers assigned at registration fire once measured."
    ),
    "promote": (
        "Promoted to default; re-audit only if `MSTG` lowering or runtime "
        "`Closure` layout changes."
    ),
    "opt-in": (
        "Reconsider when `JstgOpt` / cross-module specialization changes "
        "the baseline hot-loop mix."
    ),
    "reject": (
        "Do not reconsider unless a future target or workload invalidates "
        "the falsifying bottleneck."
    ),
}


def ab_reconsider_when(entry: dict) -> str:
    """Resolve the architectural reconsideration trigger for an A/B entry."""
    explicit = entry.get("reconsider_when")
    if isinstance(explicit, str) and explicit.strip():
        return explicit.strip()
    exp_id = str(entry.get("id", ""))
    if exp_id in AB_RECONSIDER_TRIGGERS:
        return AB_RECONSIDER_TRIGGERS[exp_id]
    verdict = str(entry.get("verdict", ""))
    return _DEFAULT_AB_RECONSIDER_BY_VERDICT.get(
        verdict,
        "Re-evaluate when target lowering or RTS representation changes.",
    )

_AB_WARM_KEYS = ("temurin_warm", "graal_warm")
_AB_NOFIB_KEYS = ("temurin_nofib", "graal_nofib")


# --------------------------------------------------------------------------
# CompilerEpoch staleness detection (Wave 41 Track A, PRD §8.1–§8.2)
#
# An A/B verdict is only valid under the lowering/RTS epochs it was
# measured under. Whenever a watched epoch component advances past an
# ``opt-in`` / ``reject`` entry's ``compiler_epoch``, that entry flips to
# ``stale-needs-reeval`` until ``scripts/run_ab_reeval.py`` re-measures it.
# ``pending`` entries carry no measurement yet, so they are never stale;
# ``promote`` entries are the default and only re-audit on layout change.
# --------------------------------------------------------------------------

STALENESS_FRESH = "fresh"
STALENESS_STALE = "stale-needs-reeval"
STALENESS_STATES = (STALENESS_FRESH, STALENESS_STALE)

# Verdicts whose measurements expire when a watched epoch advances.
STALENESS_WATCH_VERDICTS = ("opt-in", "reject")

# Lowering/RTS components whose content defines the current CompilerEpoch
# (PRD §8.1: ``JstgOpt`` / ``MstgOptGeneral`` / ``Codegen`` /
# ``JvmProductionLower`` / ``Thunk`` / ``Fiber`` / ``Abi``). Each component
# maps to the repo-relative source files hashed into its epoch digest.
COMPILER_EPOCH_COMPONENTS: dict[str, tuple[str, ...]] = {
    "jstg-opt": ("jvm/compiler/src/ghcjvm/compiler/opt/JstgOpt.java",),
    "mstg-opt-general": ("native-hs/mstg/MstgOptGeneral.hs",),
    "codegen": ("jvm/compiler/src/ghcjvm/compiler/Codegen.java",),
    "jvm-production-lower": (
        "native-hs/mstg/JvmProductionLower.hs",
    ),
    "thunk": ("jvm/rts/src/ghcjvm/rts/Thunk.java",),
    "fiber": ("jvm/rts/src/ghcjvm/rts/Fiber.java",),
    "abi": (
        "native-hs/mstg/JvmRtsAbi.hs",
        "jvm/rts/src/ghcjvm/rts/Abi.java",
    ),
}

_EPOCH_SHA_RE = re.compile(r"^[0-9a-f]{12}$")
_EPOCH_ABSENT = "absent"

# PRD-§8.1 style machine-checkable trigger tags that name a watched epoch
# component. A ``reeval_triggers`` entry may name a component directly
# (``"codegen"``) or use one of these curated aliases.
TRIGGER_COMPONENTS: dict[str, str] = {
    "jstg-lambdalift": "jstg-opt",
    "jstg-lambdalift-shifts-call-depth": "jstg-opt",
    "jvm-direct-register-pressure": "codegen",
    "fusion-scalar-boxing-strip": "mstg-opt-general",
    "spill-window-depth-retune": "codegen",
    "condy-hot-edge-retune": "codegen",
    "thunk-carrier-change": "thunk",
    "fiber-layout-change": "fiber",
    "abi-change": "abi",
}


def _sha12_bytes(raw: bytes) -> str:
    return hashlib.sha256(raw).hexdigest()[:12]


def _component_digest(paths: tuple[str, ...], root: Path) -> str:
    """12-char digest over a component's source files (``"absent"`` if none)."""
    blobs: list[bytes] = []
    for rel in sorted(paths):
        try:
            blobs.append(Path(root, rel).read_bytes())
        except OSError:
            continue
    if not blobs:
        return _EPOCH_ABSENT
    digest = hashlib.sha256()
    for blob in blobs:
        digest.update(len(blob).to_bytes(8, "big"))
        digest.update(blob)
    return digest.hexdigest()[:12]


def compute_compiler_epoch(root: str | Path = ROOT) -> dict[str, str]:
    """Current ``{component: 12-hex-digest}`` CompilerEpoch for *root*."""
    base = Path(root)
    return {
        component: _component_digest(paths, base)
        for component, paths in COMPILER_EPOCH_COMPONENTS.items()
    }


def _epoch_trigger_component(trigger: object) -> str | None:
    """Component watched by *trigger*, or None when it names nothing known."""
    if not isinstance(trigger, str) or not trigger:
        return None
    if trigger in COMPILER_EPOCH_COMPONENTS:
        return trigger
    return TRIGGER_COMPONENTS.get(trigger)


def validate_ab_epoch_metadata(entry: dict) -> None:
    """Fail closed on malformed additive A/B epoch metadata (INV-TEST-001).

    Raises ``ValueError`` when any present ``compiler_epoch`` /
    ``last_eval_commit`` / ``staleness_state`` / ``reeval_triggers`` /
    ``suite_manifest_sha256`` / ``eval_history`` / ``flag`` /
    ``interaction_group`` key is malformed. Absent keys are always valid
    (backwards compatible with pre-epoch entries).
    """
    exp_id = entry.get("id", "<unknown>")
    epoch = entry.get("compiler_epoch")
    if epoch is not None:
        if not isinstance(epoch, dict):
            raise ValueError(
                f"perf_dashboard: ab_experiment {exp_id!r} field "
                f"'compiler_epoch' must be an object "
                f"{{component: 12-hex-digest}}"
            )
        for component, digest in epoch.items():
            if (not isinstance(component, str) or not component
                    or not isinstance(digest, str)
                    or (digest != _EPOCH_ABSENT
                        and not _EPOCH_SHA_RE.match(digest))):
                raise ValueError(
                    f"perf_dashboard: ab_experiment {exp_id!r} field "
                    f"'compiler_epoch[{component!r}]' must be a 12-char "
                    f"hex digest (or {_EPOCH_ABSENT!r})"
                )
    last_eval = entry.get("last_eval_commit")
    if last_eval is not None and not isinstance(last_eval, str):
        raise ValueError(
            f"perf_dashboard: ab_experiment {exp_id!r} field "
            f"'last_eval_commit' must be a string"
        )
    staleness = entry.get("staleness_state")
    if staleness is not None and staleness not in STALENESS_STATES:
        raise ValueError(
            f"perf_dashboard: ab_experiment {exp_id!r} field "
            f"'staleness_state' must be one of {list(STALENESS_STATES)}"
        )
    triggers = entry.get("reeval_triggers")
    if triggers is not None:
        if (not isinstance(triggers, list)
                or any(not isinstance(t, str) or not t for t in triggers)):
            raise ValueError(
                f"perf_dashboard: ab_experiment {exp_id!r} field "
                f"'reeval_triggers' must be a list of non-empty strings"
            )
    manifest = entry.get("suite_manifest_sha256")
    if manifest is not None and not (
        isinstance(manifest, str) and _SHA256_HEX_RE.match(manifest)
    ):
        raise ValueError(
            f"perf_dashboard: ab_experiment {exp_id!r} field "
            f"'suite_manifest_sha256' must be SHA-256 hex"
        )
    history = entry.get("eval_history")
    if history is not None:
        if not isinstance(history, list) or any(
            not isinstance(record, dict) for record in history
        ):
            raise ValueError(
                f"perf_dashboard: ab_experiment {exp_id!r} field "
                f"'eval_history' must be a list of objects"
            )
        for record in history:
            verdict = record.get("verdict")
            if verdict is not None and verdict not in AB_VERDICTS:
                raise ValueError(
                    f"perf_dashboard: ab_experiment {exp_id!r} "
                    f"'eval_history' record has unsupported verdict "
                    f"{verdict!r}"
                )
    flag = entry.get("flag")
    if flag is not None and not isinstance(flag, str):
        raise ValueError(
            f"perf_dashboard: ab_experiment {exp_id!r} field "
            f"'flag' must be a string"
        )
    group = entry.get("interaction_group")
    if group is not None and (
        not isinstance(group, list)
        or any(not isinstance(item, str) for item in group)
    ):
        raise ValueError(
            f"perf_dashboard: ab_experiment {exp_id!r} field "
            f"'interaction_group' must be a list of strings"
        )


def ab_staleness_state(
    entry: dict,
    current_epoch: dict[str, str] | None = None,
) -> str:
    """``"stale-needs-reeval"`` when a watched epoch outran this entry.

    An ``opt-in`` / ``reject`` entry with a non-empty ``reeval_triggers``
    list is stale when any trigger's component digest differs from the
    entry's ``compiler_epoch`` (including a missing/empty epoch, which
    predates epoch tracking). ``pending`` / ``promote`` verdicts and
    trigger-less entries are always ``"fresh"``. Unknown trigger names
    never fire (forward compatible, never a false stale).
    """
    if entry.get("verdict") not in STALENESS_WATCH_VERDICTS:
        return STALENESS_FRESH
    triggers = entry.get("reeval_triggers") or []
    if not triggers:
        return STALENESS_FRESH
    if current_epoch is None:
        current_epoch = compute_compiler_epoch()
    recorded = entry.get("compiler_epoch") or {}
    if not isinstance(recorded, dict) or not recorded:
        return STALENESS_STALE
    for trigger in triggers:
        component = _epoch_trigger_component(trigger)
        if component is None or component not in current_epoch:
            continue
        if recorded.get(component) != current_epoch[component]:
            return STALENESS_STALE
    return STALENESS_FRESH


def stale_ab_experiments(
    history: dict,
    current_epoch: dict[str, str] | None = None,
) -> list[dict]:
    """A/B entries currently reading ``stale-needs-reeval`` (id order)."""
    if current_epoch is None:
        current_epoch = compute_compiler_epoch()
    stale: list[dict] = []
    experiments = history.get("ab_experiments", [])
    if not isinstance(experiments, list):
        return stale
    for entry in experiments:
        if not isinstance(entry, dict):
            continue
        try:
            state = ab_staleness_state(entry, current_epoch)
        except (TypeError, AttributeError):
            continue
        if state == STALENESS_STALE:
            triggers = entry.get("reeval_triggers") or []
            stale.append({
                "id": entry.get("id"),
                "verdict": entry.get("verdict"),
                "staleness_state": STALENESS_STALE,
                "reeval_triggers": list(triggers),
                "last_eval_commit": entry.get("last_eval_commit"),
                "compiler_epoch": entry.get("compiler_epoch"),
            })
    return sorted(stale, key=lambda item: str(item.get("id", "")))


def ab_pct_change(base_geomean: float, exp_geomean: float) -> float:
    """Percent change of the experiment geomean vs the baseline geomean.

    ``-4.3%`` means the experiment is ``4.3%`` faster (lower ratio).
    """
    return ((exp_geomean / base_geomean) - 1.0) * 100.0


def _ab_valid_ratio(value: object) -> float | None:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        return None
    if not math.isfinite(value) or value <= 0:
        return None
    return float(value)


# Native-denominator drift gate: a paired cell whose native wall time
# moves more than this fraction between the base and experiment arms is
# flagged (the ratio-of-ratios mirage of audit §2.1 was a 17.2% drift).
AB_NATIVE_DRIFT_THRESHOLD = 0.02


def _ab_finite_ms(value: object) -> float | None:
    """Finite strictly-positive millisecond value, else None."""
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        return None
    if not math.isfinite(value) or value <= 0:
        return None
    return float(value)


def _ab_side_ms(entry: dict, warm_key: str, cold_key: str) -> float | None:
    """Millisecond wall time for a warm map entry (cold fallback)."""
    return _ab_finite_ms(entry.get(warm_key, entry.get(cold_key)))


def _is_subtick_native_timer_degeneracy(entry: dict) -> bool:
    """True when all JVM blocks completed cleanly with finite ``jvm_mean_ns``,
    zero censored blocks, and ``ratio`` is ``None`` solely because a sub-tick
    native fork sample was non-positive (e.g. ``sentinel-t22671`` ~44 ns on M1).
    """
    try:
        jvm_blocks = int(entry.get("jvm_blocks", 0) or 0)
        censored = int(entry.get("censored_blocks", 0) or 0)
    except (TypeError, ValueError):
        return False
    if jvm_blocks <= 0 or censored != 0:
        return False
    if _ab_finite_ms(entry.get("jvm_mean_ns")) is None:
        return False
    note = str(entry.get("note") or "")
    return "nonpositive fork statistic" in note


def _ab_raw_attempts(
    raw_cells: list[dict] | None, runtime: str
) -> tuple[set[str], set[str], set[str]]:
    """Warm cells attempted in raw campaign cells for *runtime*.

    Returns ``(attempted, with_native, subtick_degenerate)``: every warm-kind
    cell id seen for the runtime, the subset with a positive native block count
    or a valid native mean, and the subset whose only exclusion is sub-tick
    native timer degeneracy while all JVM blocks succeeded cleanly.
    """
    attempted: set[str] = set()
    with_native: set[str] = set()
    subtick_degenerate: set[str] = set()
    for entry in raw_cells or []:
        if not isinstance(entry, dict) or entry.get("runtime") != runtime:
            continue
        parts = _bench_cell_parts(entry)
        if parts is None:
            continue
        cell_id, kind = parts
        if kind != "warm":
            continue
        attempted.add(cell_id)
        if _is_subtick_native_timer_degeneracy(entry):
            subtick_degenerate.add(cell_id)
        try:
            native_blocks = int(entry.get("native_blocks", 0) or 0)
        except (TypeError, ValueError):
            native_blocks = 0
        if native_blocks > 0 or _ab_finite_ms(
            entry.get("native_mean_ns")
        ) is not None:
            with_native.add(cell_id)
    return attempted, with_native, subtick_degenerate


def _ab_crashed_warm_cells(
    base: dict[str, dict],
    exp: dict[str, dict],
    exp_raw_cells: list[dict] | None,
    runtime: str,
    base_raw_cells: list[dict] | None = None,
) -> list[str]:
    """Cells valid in base (or native-measured in exp) that exp dropped.

    A cell counts as crashed/dropped when it had a valid JVM measurement
    in ``base`` — or a positive native block count in the experiment arm
    without already failing in ``base_raw_cells`` — was attempted in the
    experiment arm, and failed to produce a valid JVM measurement (excluding
    sub-tick native timer degeneracy where all JVM blocks succeeded cleanly).
    Cells never attempted in exp (subset experiments) are NOT flagged.
    """
    if not exp_raw_cells:
        return []
    attempted, with_native, exp_subtick = _ab_raw_attempts(
        exp_raw_cells, runtime
    )
    base_preexisting_fail: set[str] = set()
    if base_raw_cells:
        base_attempted, _, base_subtick = _ab_raw_attempts(
            base_raw_cells, runtime
        )
        base_preexisting_fail = (
            base_attempted - set(base) - base_subtick
        )
    unilateral_with_native = with_native - base_preexisting_fail
    candidates = (set(base) | unilateral_with_native) & attempted
    return sorted(
        candidate
        for candidate in candidates
        if candidate not in exp and candidate not in exp_subtick
    )


def ab_warm_metric(
    base: dict[str, dict[str, float]],
    exp: dict[str, dict[str, float]],
    *,
    base_raw_cells: list[dict] | None = None,
    exp_raw_cells: list[dict] | None = None,
    runtime: str = "temurin",
    shared_native: bool | None = None,
) -> dict:
    """Paired warm A/B metric from two ``bench_cells_to_map`` outputs.

    Pairs on common ``cell_id`` keys; ``base_geomean``/``exp_geomean``
    are geometric means of the paired ratios on each side.

    Beyond ratios, every paired cell also records direct ``jvm_ms`` wall
    times (``jvm_ms_delta_pct`` is the paired JVM-wall geomean delta) and
    native-denominator drift: cells whose native wall time moves more than
    ``AB_NATIVE_DRIFT_THRESHOLD`` (2%) land in ``native_drift_cells``.
    ``shared_native`` is True when base and exp share identical native
    measurements (auto-detected, or forced via ``shared_native=True``,
    e.g. after ``--reuse-native-from`` / ``--ab-shared-native``).

    When the raw experiment campaign cells are supplied (as
    :py:func:`ab_compute_warm_metric` does), cells valid in base but
    failed/dropped in exp are recorded in ``crashed_or_dropped_cells``
    with ``has_crashes`` set — instead of silently shrinking ``paired``
    (audit §2.2 survivorship bias).
    """
    cells: dict[str, dict[str, float | None]] = {}
    for cell_id in sorted(set(base) & set(exp)):
        base_ratio = _ab_valid_ratio(base[cell_id].get("ratio"))
        if base_ratio is None:
            base_ratio = _ab_valid_ratio(base[cell_id].get("cold_ratio"))
        exp_ratio = _ab_valid_ratio(exp[cell_id].get("ratio"))
        if exp_ratio is None:
            exp_ratio = _ab_valid_ratio(exp[cell_id].get("cold_ratio"))
        if base_ratio is None or exp_ratio is None:
            continue
        record: dict[str, float | None] = {
            "base_ratio": base_ratio,
            "exp_ratio": exp_ratio,
            "pct_change": ab_pct_change(base_ratio, exp_ratio),
        }
        base_jvm_ms = _ab_side_ms(base[cell_id], "jvm_ms", "jvm_cold_ms")
        exp_jvm_ms = _ab_side_ms(exp[cell_id], "jvm_ms", "jvm_cold_ms")
        base_native_ms = _ab_side_ms(
            base[cell_id], "native_ms", "native_cold_ms"
        )
        exp_native_ms = _ab_side_ms(
            exp[cell_id], "native_ms", "native_cold_ms"
        )
        record["base_jvm_ms"] = base_jvm_ms
        record["exp_jvm_ms"] = exp_jvm_ms
        record["jvm_pct_change"] = (
            ab_pct_change(base_jvm_ms, exp_jvm_ms)
            if base_jvm_ms is not None and exp_jvm_ms is not None
            else None
        )
        record["base_native_ms"] = base_native_ms
        record["exp_native_ms"] = exp_native_ms
        record["native_drift_pct"] = (
            ab_pct_change(base_native_ms, exp_native_ms)
            if base_native_ms is not None and exp_native_ms is not None
            else None
        )
        cells[cell_id] = record
    base_geo = safe_geomean([c["base_ratio"] for c in cells.values()])
    exp_geo = safe_geomean([c["exp_ratio"] for c in cells.values()])
    pct = (
        ab_pct_change(base_geo, exp_geo)
        if base_geo is not None and exp_geo is not None
        else None
    )
    jvm_base_vals = [
        c["base_jvm_ms"]
        for c in cells.values()
        if c["base_jvm_ms"] is not None and c["exp_jvm_ms"] is not None
    ]
    jvm_exp_vals = [
        c["exp_jvm_ms"]
        for c in cells.values()
        if c["base_jvm_ms"] is not None and c["exp_jvm_ms"] is not None
    ]
    jvm_base_geo = safe_geomean([float(v) for v in jvm_base_vals])
    jvm_exp_geo = safe_geomean([float(v) for v in jvm_exp_vals])
    jvm_pct = (
        ab_pct_change(jvm_base_geo, jvm_exp_geo)
        if jvm_base_geo is not None and jvm_exp_geo is not None
        else None
    )
    drifts = [
        (cell_id, c["native_drift_pct"])
        for cell_id, c in cells.items()
        if c["native_drift_pct"] is not None
    ]
    native_drift_cells = sorted(
        cell_id
        for cell_id, drift in drifts
        if abs(float(drift)) / 100.0 > AB_NATIVE_DRIFT_THRESHOLD
    )
    native_max_abs_drift = (
        max(abs(float(drift)) for _, drift in drifts) if drifts else None
    )
    comparable_native = [
        (c["base_native_ms"], c["exp_native_ms"])
        for c in cells.values()
        if c["base_native_ms"] is not None
        and c["exp_native_ms"] is not None
    ]
    auto_shared = bool(comparable_native) and all(
        base_ms == exp_ms for base_ms, exp_ms in comparable_native
    )
    crashed = _ab_crashed_warm_cells(
        base, exp, exp_raw_cells, runtime, base_raw_cells=base_raw_cells
    )
    return {
        "paired": len(cells),
        "base_geomean": base_geo,
        "exp_geomean": exp_geo,
        "pct_change": pct,
        "cells": cells,
        "jvm_ms_geomean_base": jvm_base_geo,
        "jvm_ms_geomean_exp": jvm_exp_geo,
        "jvm_ms_delta_pct": jvm_pct,
        "native_ms_max_abs_drift_pct": native_max_abs_drift,
        "native_drift_cells": native_drift_cells,
        "shared_native": bool(shared_native)
        if shared_native is not None
        else auto_shared,
        "crashed_or_dropped_cells": crashed,
        "has_crashes": bool(crashed),
    }


def ab_compute_warm_metric(
    base_path: str | Path,
    exp_path: str | Path,
    runtime: str,
    *,
    shared_native: bool | None = None,
) -> dict:
    """Paired warm A/B metric from two bench campaign JSON files.

    Raw campaign cells ride along so unilaterally crashed/dropped
    experiment cells are recorded (not silently dropped), and native
    denominators shared across arms auto-detect as ``shared_native``.
    """
    base_cells = load_bench_cells(base_path)
    exp_cells = load_bench_cells(exp_path)
    base = bench_cells_to_map(base_cells, runtime=runtime)
    exp = bench_cells_to_map(exp_cells, runtime=runtime)
    return ab_warm_metric(
        base,
        exp,
        base_raw_cells=base_cells,
        exp_raw_cells=exp_cells,
        runtime=runtime,
        shared_native=shared_native,
    )


def _nofib_ok_records(data: dict) -> dict[str, dict]:
    """Byte-identical NoFib records keyed by benchmark name.

    Only records with ``ok (byte-identical)`` status, ``ok is True``,
    and a valid ``ratio_jvm_native`` qualify; timing medians ride along
    when present for direct ``jvm_ms`` deltas and native drift flagging.
    """
    out: dict[str, dict] = {}
    if not isinstance(data, dict):
        return out
    results = data.get("results")
    if not isinstance(results, list):
        return out
    for entry in results:
        if not isinstance(entry, dict) or not _is_ok_nofib_result(entry):
            continue
        ratio = _ab_valid_ratio(entry.get("ratio_jvm_native"))
        if ratio is None:
            continue
        out[str(entry.get("benchmark"))] = entry
    return out


def _nofib_ok_ratios(data: dict) -> dict[str, float]:
    """Byte-identical ``{benchmark: ratio_jvm_native}`` pairs only."""
    return {
        name: float(entry["ratio_jvm_native"])
        for name, entry in _nofib_ok_records(data).items()
    }


def _nofib_results_by_name(data: dict) -> dict[str, dict]:
    """All NoFib result records (any status) keyed by benchmark name."""
    out: dict[str, dict] = {}
    if not isinstance(data, dict):
        return out
    results = data.get("results")
    if not isinstance(results, list):
        return out
    for entry in results:
        if isinstance(entry, dict) and entry.get("benchmark") is not None:
            out[str(entry.get("benchmark"))] = entry
    return out


def _nofib_crashed_benchmarks(
    base_data: dict, exp_data: dict
) -> list[str]:
    """Benchmarks valid in base (or native-measured in exp) that exp dropped.

    A benchmark counts as crashed/dropped when it passed byte-identical
    in ``base`` — or carries a valid native median in the experiment arm —
    was attempted in the experiment arm, but did not pass there (crashed
    ``rewrite``-style ``status: 4`` runs, ``blocked:*`` outcomes, or any
    other non-``ok`` result). Benchmarks never attempted in exp (subset
    experiments) are NOT flagged.
    """
    base_ok = _nofib_ok_records(base_data)
    base_results = _nofib_results_by_name(base_data)
    exp_results = _nofib_results_by_name(exp_data)
    crashed: set[str] = set()
    for name in base_ok:
        if name in exp_results and not _is_ok_nofib_result(exp_results[name]):
            crashed.add(name)
    for name, entry in exp_results.items():
        if _is_ok_nofib_result(entry):
            continue
        if name in base_results and not _is_ok_nofib_result(base_results[name]):
            continue
        if _ab_finite_ms(entry.get("native_ms_median")) is not None:
            crashed.add(name)
    return sorted(crashed)


def ab_nofib_metric(
    base_data: dict,
    exp_data: dict,
    *,
    shared_native: bool | None = None,
) -> dict:
    """Paired NoFib A/B metric from two ``run_nofib.py`` JSON objects.

    Pairs on common benchmark names where both sides passed
    byte-identical, so a 3-benchmark shootout experiment pairs cleanly
    against a full 118-benchmark baseline run.

    Like :py:func:`ab_warm_metric`, every paired benchmark also records
    direct ``jvm_ms`` medians (``jvm_ms_delta_pct``), native-denominator
    drift (``native_drift_cells`` over ``AB_NATIVE_DRIFT_THRESHOLD``),
    ``shared_native``, and unilaterally crashed/dropped benchmarks
    (``crashed_or_dropped_cells`` / ``has_crashes``).
    """
    base = _nofib_ok_records(base_data)
    exp = _nofib_ok_records(exp_data)
    benchmarks: dict[str, dict[str, float | None]] = {}
    for name in sorted(set(base) & set(exp)):
        base_ratio = float(base[name]["ratio_jvm_native"])
        exp_ratio = float(exp[name]["ratio_jvm_native"])
        record: dict[str, float | None] = {
            "base_ratio": base_ratio,
            "exp_ratio": exp_ratio,
            "pct_change": ab_pct_change(base_ratio, exp_ratio),
        }
        base_jvm_ms = _ab_finite_ms(base[name].get("jvm_ms_median"))
        exp_jvm_ms = _ab_finite_ms(exp[name].get("jvm_ms_median"))
        base_native_ms = _ab_finite_ms(base[name].get("native_ms_median"))
        exp_native_ms = _ab_finite_ms(exp[name].get("native_ms_median"))
        record["base_jvm_ms"] = base_jvm_ms
        record["exp_jvm_ms"] = exp_jvm_ms
        record["jvm_pct_change"] = (
            ab_pct_change(base_jvm_ms, exp_jvm_ms)
            if base_jvm_ms is not None and exp_jvm_ms is not None
            else None
        )
        record["base_native_ms"] = base_native_ms
        record["exp_native_ms"] = exp_native_ms
        record["native_drift_pct"] = (
            ab_pct_change(base_native_ms, exp_native_ms)
            if base_native_ms is not None and exp_native_ms is not None
            else None
        )
        benchmarks[name] = record
    base_geo = safe_geomean([b["base_ratio"] for b in benchmarks.values()])
    exp_geo = safe_geomean([b["exp_ratio"] for b in benchmarks.values()])
    pct = (
        ab_pct_change(base_geo, exp_geo)
        if base_geo is not None and exp_geo is not None
        else None
    )
    jvm_base_vals = [
        b["base_jvm_ms"]
        for b in benchmarks.values()
        if b["base_jvm_ms"] is not None and b["exp_jvm_ms"] is not None
    ]
    jvm_exp_vals = [
        b["exp_jvm_ms"]
        for b in benchmarks.values()
        if b["base_jvm_ms"] is not None and b["exp_jvm_ms"] is not None
    ]
    jvm_base_geo = safe_geomean([float(v) for v in jvm_base_vals])
    jvm_exp_geo = safe_geomean([float(v) for v in jvm_exp_vals])
    jvm_pct = (
        ab_pct_change(jvm_base_geo, jvm_exp_geo)
        if jvm_base_geo is not None and jvm_exp_geo is not None
        else None
    )
    drifts = [
        (name, b["native_drift_pct"])
        for name, b in benchmarks.items()
        if b["native_drift_pct"] is not None
    ]
    native_drift_cells = sorted(
        name
        for name, drift in drifts
        if abs(float(drift)) / 100.0 > AB_NATIVE_DRIFT_THRESHOLD
    )
    native_max_abs_drift = (
        max(abs(float(drift)) for _, drift in drifts) if drifts else None
    )
    comparable_native = [
        (b["base_native_ms"], b["exp_native_ms"])
        for b in benchmarks.values()
        if b["base_native_ms"] is not None
        and b["exp_native_ms"] is not None
    ]
    auto_shared = bool(comparable_native) and all(
        base_ms == exp_ms for base_ms, exp_ms in comparable_native
    )
    crashed = _nofib_crashed_benchmarks(base_data, exp_data)
    return {
        "paired": len(benchmarks),
        "base_geomean": base_geo,
        "exp_geomean": exp_geo,
        "pct_change": pct,
        "benchmarks": benchmarks,
        "jvm_ms_geomean_base": jvm_base_geo,
        "jvm_ms_geomean_exp": jvm_exp_geo,
        "jvm_ms_delta_pct": jvm_pct,
        "native_ms_max_abs_drift_pct": native_max_abs_drift,
        "native_drift_cells": native_drift_cells,
        "shared_native": bool(shared_native)
        if shared_native is not None
        else auto_shared,
        "crashed_or_dropped_cells": crashed,
        "has_crashes": bool(crashed),
    }


def ab_compute_nofib_metric(
    base_path: str | Path,
    exp_path: str | Path,
    *,
    shared_native: bool | None = None,
) -> dict:
    """Paired NoFib A/B metric from two nofib JSON files."""
    return ab_nofib_metric(
        load_nofib_json(base_path),
        load_nofib_json(exp_path),
        shared_native=shared_native,
    )


def ab_key_deltas(entry: dict) -> tuple[tuple[str, float], tuple[str, float]] | None:
    """Best (most negative %) and worst (most positive %) paired deltas.

    Scans warm cells (both runtimes) and NoFib benchmarks; returns
    ``((winner_name, winner_pct), (loser_name, loser_pct))`` or None
    when the entry carries no paired metric data.
    """
    items: list[tuple[str, float]] = []
    for key in _AB_WARM_KEYS:
        for name, info in (((entry.get(key) or {}).get("cells")) or {}).items():
            pct = info.get("pct_change") if isinstance(info, dict) else None
            if isinstance(pct, (int, float)) and math.isfinite(pct):
                items.append((str(name), float(pct)))
    for key in _AB_NOFIB_KEYS:
        for name, info in (
            ((entry.get(key) or {}).get("benchmarks")) or {}
        ).items():
            pct = info.get("pct_change") if isinstance(info, dict) else None
            if isinstance(pct, (int, float)) and math.isfinite(pct):
                items.append((str(name), float(pct)))
    if not items:
        return None
    winner = min(items, key=lambda item: item[1])
    loser = max(items, key=lambda item: item[1])
    return (winner, loser)


def upsert_ab_experiment(history: dict, entry: dict) -> dict:
    """Insert or replace an A/B experiment by id, keeping id order."""
    for field in ("id", "timestamp", "commit", "label", "verdict", "notes"):
        if field not in entry:
            raise ValueError(
                f"perf_dashboard: ab_experiment missing required field {field!r}"
            )
    if entry.get("verdict") not in AB_VERDICTS:
        raise ValueError(
            f"perf_dashboard: ab_experiment {entry.get('id')!r} has "
            f"unsupported verdict {entry.get('verdict')!r} "
            f"(expected one of {', '.join(AB_VERDICTS)})"
        )
    reconsider = entry.get("reconsider_when")
    if reconsider is not None and not isinstance(reconsider, str):
        raise ValueError(
            f"perf_dashboard: ab_experiment {entry.get('id')!r} field "
            f"'reconsider_when' must be a string"
        )
    validate_ab_epoch_metadata(entry)
    experiments = [
        e for e in history.get("ab_experiments", []) if e.get("id") != entry["id"]
    ]
    experiments.append(entry)
    history["ab_experiments"] = sorted(experiments, key=lambda e: str(e.get("id", "")))
    return history


# --------------------------------------------------------------------------
# History ledger
# --------------------------------------------------------------------------

_REQUIRED_SNAPSHOT_FIELDS = (
    "id",
    "timestamp",
    "commit",
    "label",
    "suite_summary",
    "cells",
)


def load_history(path: str | Path) -> dict:
    """Load and validate the history ledger (creates an empty one if absent)."""
    path = Path(path)
    if not path.exists():
        return {"schema_version": SCHEMA_VERSION, "scale": SCALE, "snapshots": []}
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except json.JSONDecodeError as exc:
        raise ValueError(f"perf_dashboard: {path}: invalid JSON: {exc}") from exc
    if not isinstance(data, dict):
        raise ValueError(f"perf_dashboard: {path}: history must be a JSON object")
    if data.get("schema_version") != SCHEMA_VERSION:
        raise ValueError(
            f"perf_dashboard: {path}: unsupported schema_version "
            f"{data.get('schema_version')!r} (expected {SCHEMA_VERSION})"
        )
    if data.get("scale") != SCALE:
        raise ValueError(
            f"perf_dashboard: {path}: unsupported scale {data.get('scale')!r} "
            f"(expected {SCALE!r})"
        )
    snapshots = data.get("snapshots")
    if not isinstance(snapshots, list):
        raise ValueError(
            f"perf_dashboard: {path}: 'snapshots' must be a list"
        )
    for snap in snapshots:
        if not isinstance(snap, dict):
            raise ValueError(
                f"perf_dashboard: {path}: snapshot entry is not an object"
            )
        for field in _REQUIRED_SNAPSHOT_FIELDS:
            if field not in snap:
                raise ValueError(
                    f"perf_dashboard: {path}: snapshot "
                    f"{snap.get('id', '<unknown>')!r} missing required "
                    f"field {field!r}"
                )
        if not isinstance(snap["cells"], dict):
            raise ValueError(
                f"perf_dashboard: {path}: snapshot {snap.get('id')!r} "
                "field 'cells' must be an object"
            )
    data["snapshots"] = sorted(snapshots, key=lambda s: (s.get("timestamp", ""), s.get("id", "")))
    if "ab_experiments" in data:
        ab_experiments = data["ab_experiments"]
        if not isinstance(ab_experiments, list):
            raise ValueError(
                f"perf_dashboard: {path}: 'ab_experiments' must be a list"
            )
        for entry in ab_experiments:
            if not isinstance(entry, dict):
                raise ValueError(
                    f"perf_dashboard: {path}: ab_experiment entry is not an object"
                )
            if entry.get("verdict") not in AB_VERDICTS:
                raise ValueError(
                    f"perf_dashboard: {path}: ab_experiment "
                    f"{entry.get('id', '<unknown>')!r} has unsupported verdict "
                    f"{entry.get('verdict')!r}"
                )
            reconsider = entry.get("reconsider_when")
            if reconsider is not None and not isinstance(reconsider, str):
                raise ValueError(
                    f"perf_dashboard: {path}: ab_experiment "
                    f"{entry.get('id', '<unknown>')!r} field 'reconsider_when' "
                    f"must be a string"
                )
            try:
                validate_ab_epoch_metadata(entry)
            except ValueError as exc:
                raise ValueError(f"perf_dashboard: {path}: {exc}") from exc
        data["ab_experiments"] = sorted(
            ab_experiments, key=lambda e: str(e.get("id", ""))
        )
    return data


def save_history(path: str | Path, history: dict) -> None:
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(history, indent=2, sort_keys=False) + "\n")


def upsert_snapshot(history: dict, snapshot: dict) -> dict:
    """Insert or replace a snapshot by id, keeping chronological order."""
    for field in _REQUIRED_SNAPSHOT_FIELDS:
        if field not in snapshot:
            raise ValueError(
                f"perf_dashboard: snapshot missing required field {field!r}"
            )
    snapshots = [s for s in history.get("snapshots", []) if s.get("id") != snapshot["id"]]
    snapshots.append(snapshot)
    history["snapshots"] = sorted(snapshots, key=lambda s: (s.get("timestamp", ""), s.get("id", "")))
    return history


# --------------------------------------------------------------------------
# Longitudinal wave gates (target movement + host consistency)
# --------------------------------------------------------------------------

_DEFAULT_CLAIM_MIN_DROP_PCT = 15.0
_CANONICAL_WAVE_HOST = "aarch64-darwin-3"
# Tolerance for drop comparisons: ratio/JVM-ms drops are computed in
# floating point, so an exact-boundary claim (e.g. 20.0% vs 20.0%) must
# not refuse on representation dust. A genuine miss (19.9% vs 20%)
# still fails closed.
_DROP_EPS_PCT = 1e-9


def _is_longitudinal_wave_id(snapshot_id: str | None) -> bool:
    """True iff *snapshot_id* names a longitudinal ``post-wave`` snapshot."""
    return isinstance(snapshot_id, str) and "post-wave" in snapshot_id.lower()


def _canonical_wave_host(history: dict, exclude_id: str | None = None) -> str | None:
    """Canonical host for the longitudinal ``post-wave`` series.

    When any prior ``post-wave`` snapshot ran on ``aarch64-darwin-3``,
    that host is canonical; otherwise the latest prior ``post-wave``
    snapshot's host (when non-null) is canonical.
    """
    snapshots = history.get("snapshots", [])
    if not isinstance(snapshots, list):
        return None
    latest_host: str | None = None
    for snap in reversed(snapshots):
        if not isinstance(snap, dict):
            continue
        if exclude_id is not None and snap.get("id") == exclude_id:
            continue
        if not _is_longitudinal_wave_id(snap.get("id")):
            continue
        host = snap.get("host")
        if isinstance(host, str) and host:
            latest_host = host
        if host == _CANONICAL_WAVE_HOST:
            return _CANONICAL_WAVE_HOST
    return latest_host


def _parse_claim_spec(spec: object) -> tuple[str, float]:
    """Parse ``CELL[:MIN_DROP_PCT]`` into ``(cell, min_drop_pct)``."""
    if not isinstance(spec, str):
        raise ValueError(
            f"perf_dashboard: malformed --claim-target {spec!r} "
            "(expected <cell>[:<min_drop_pct>])"
        )
    text = spec.strip()
    if not text:
        raise ValueError(
            "perf_dashboard: malformed --claim-target '' "
            "(expected <cell>[:<min_drop_pct>])"
        )
    cell = text
    min_drop = _DEFAULT_CLAIM_MIN_DROP_PCT
    if ":" in text:
        head, _, tail = text.rpartition(":")
        try:
            parsed = float(tail)
        except (TypeError, ValueError):
            parsed = None
        if parsed is not None:
            cell = head.strip()
            min_drop = parsed
    if not cell:
        raise ValueError(
            f"perf_dashboard: malformed --claim-target {spec!r} "
            "(expected <cell>[:<min_drop_pct>])"
        )
    if not math.isfinite(min_drop) or min_drop <= 0 or min_drop >= 100:
        raise ValueError(
            f"perf_dashboard: invalid --claim-target {spec!r}: "
            f"min_drop_pct must satisfy 0 < pct < 100 (got {min_drop!r})"
        )
    return cell, float(min_drop)


def _resolve_claim_cell(
    cells: dict, cell_key: str
) -> tuple[str, dict | None]:
    """Resolve a claimed cell, expanding a bare ``<bench>`` shorthand."""
    if not isinstance(cells, dict):
        return cell_key, None
    entry = cells.get(cell_key)
    if isinstance(entry, dict):
        return cell_key, entry
    if ":" not in cell_key:
        fallback = f"{cell_key}:default"
        entry = cells.get(fallback)
        if isinstance(entry, dict):
            return fallback, entry
    return cell_key, None


def _positive_number(value: object) -> float | None:
    if isinstance(value, bool):
        return None
    if isinstance(value, (int, float)) and math.isfinite(value) and value > 0:
        return float(value)
    return None


def _claim_cell_drop(
    curr_cell: dict, prev_cell: dict
) -> tuple[str, float, float, float]:
    """Best percentage drop for one claimed cell.

    Uses ``(warm_ratio, jvm_warm_ms)`` — or ``(cold_ratio, jvm_cold_ms)``
    when warm is absent in the current cell. When direct ``jvm_*_ms`` is
    present in both snapshots it is authoritative (preventing an inflated
    ``native_*_ms`` denominator from manufacturing a phantom ``--claim-target``
    pass while ``jvm_*_ms`` stayed flat or worsened); falls back to the
    ratio drop only when ``jvm_*_ms`` is absent. Returns
    ``(mode, prev_ratio, curr_ratio, effective_drop)``.
    """
    warm_ratio = _positive_number(curr_cell.get("warm_ratio"))
    if warm_ratio is not None:
        mode = "warm"
        ratio_key, jvm_key = "warm_ratio", "jvm_warm_ms"
    else:
        mode = "cold"
        ratio_key, jvm_key = "cold_ratio", "jvm_cold_ms"
    ratio_drop: float | None = None
    jvm_drop: float | None = None
    prev_ratio = _positive_number(prev_cell.get(ratio_key))
    curr_ratio = _positive_number(curr_cell.get(ratio_key))
    if prev_ratio is not None and curr_ratio is not None:
        ratio_drop = (1.0 - curr_ratio / prev_ratio) * 100.0
    prev_jvm = _positive_number(prev_cell.get(jvm_key))
    curr_jvm = _positive_number(curr_cell.get(jvm_key))
    if prev_jvm is not None and curr_jvm is not None:
        jvm_drop = (1.0 - curr_jvm / prev_jvm) * 100.0
    if jvm_drop is None and ratio_drop is None:
        raise ValueError(
            "perf_dashboard: --claim-target has no positive paired "
            f"measurement for mode={mode} "
            f"(ratio {prev_cell.get(ratio_key)!r} -> "
            f"{curr_cell.get(ratio_key)!r}, jvm_ms "
            f"{prev_cell.get(jvm_key)!r} -> {curr_cell.get(jvm_key)!r}); "
            "run JFR/firing-count diagnosis or route non-moving "
            "experiments to --ingest-ab --ab-verdict opt-in|reject"
        )
    best = jvm_drop if jvm_drop is not None else float(ratio_drop)
    if prev_ratio is None or curr_ratio is None:
        prev_ratio = prev_jvm if prev_jvm is not None else 0.0
        curr_ratio = curr_jvm if curr_jvm is not None else 0.0
    return mode, float(prev_ratio), float(curr_ratio), float(best)


def _validate_max_regression_pct(value: object, flag: str) -> float | None:
    """Validated collateral-regression cap (``None`` stays ``None``)."""
    if value is None:
        return None
    if (
        isinstance(value, bool)
        or not isinstance(value, (int, float))
        or not math.isfinite(value)
        or value < 0
    ):
        raise ValueError(
            f"perf_dashboard: invalid {flag} {value!r}: "
            "must be a finite percentage >= 0"
        )
    return float(value)


def _normalize_allowed_cells(
    allowed: list[str] | None,
) -> tuple[set[str], set[str]]:
    """Split ``--allow-cell-regression`` entries into exact + bare sets.

    Entries naming a full cell (``tak:default``) match exactly; bare
    benchmark entries (``tak``) additionally match that benchmark's
    ``:default`` cell (mirroring ``_resolve_claim_cell`` shorthand).
    """
    exact: set[str] = set()
    bare: set[str] = set()
    for item in allowed or []:
        if not isinstance(item, str):
            continue
        text = item.strip()
        if not text:
            continue
        exact.add(text)
        if ":" not in text:
            bare.add(text)
    return exact, bare


def _cell_is_allowed(
    cell_id: str, exact: set[str], bare: set[str]
) -> bool:
    """True when *cell_id* is exempted from collateral regression caps."""
    if cell_id in exact:
        return True
    if ":" in cell_id and cell_id.split(":")[0] in bare:
        return True
    return False


def _paired_geomeans(
    snapshot_cells: dict, ref_cells: dict, ratio_key: str
) -> tuple[list[float], list[float]]:
    """Paired ratio lists for cells present in both snapshots."""
    curr_ratios: list[float] = []
    prev_ratios: list[float] = []
    for cell_id, curr_entry in snapshot_cells.items():
        if not isinstance(curr_entry, dict):
            continue
        prev_entry = ref_cells.get(cell_id)
        if not isinstance(prev_entry, dict):
            continue
        curr_ratio = _positive_number(curr_entry.get(ratio_key))
        prev_ratio = _positive_number(prev_entry.get(ratio_key))
        if curr_ratio is not None and prev_ratio is not None:
            curr_ratios.append(curr_ratio)
            prev_ratios.append(prev_ratio)
    return curr_ratios, prev_ratios


def verify_wave_claims(
    snapshot: dict,
    ref_snapshot: dict,
    claim_targets: list[str] | None = None,
    min_geomean_drop_pct: float | None = None,
    max_warm_geomean_regression_pct: float | None = None,
    max_cold_geomean_regression_pct: float | None = None,
    max_cell_regression_pct: float | None = None,
    allowed_cell_regressions: list[str] | None = None,
    allow_native_rebaseline: bool = False,
) -> dict:
    """Fail closed unless claimed target cells (or the geomean) moved.

    Raises ``ValueError`` without mutating either snapshot on any
    failure; on success records ``verified_claims`` and the
    ``baseline_snapshot`` id in ``snapshot["method"]``.

    Collateral regression caps additionally fail closed on silent
    backsliding elsewhere: the paired warm/cold geomean may not rise
    more than its cap, and no non-exempted warm cell with a
    ``>= 5.0`` ms baseline may regress more than the per-cell cap
    (both ratio and direct ``jvm_warm_ms`` must exceed it, so pure
    native-denominator noise never false-trips). Sidecar
    ``SPECULATION_ABORT_STORM`` / ``ALLOCATION_SPIKE`` guards are
    always active (outside ``allowed_cell_regressions``) whenever
    telemetry is present.
    """
    max_warm_cap = _validate_max_regression_pct(
        max_warm_geomean_regression_pct, "--max-warm-geomean-regression-pct")
    max_cold_cap = _validate_max_regression_pct(
        max_cold_geomean_regression_pct, "--max-cold-geomean-regression-pct")
    max_cell_cap = _validate_max_regression_pct(
        max_cell_regression_pct, "--max-cell-regression-pct")
    allowed_exact, allowed_bare = _normalize_allowed_cells(
        allowed_cell_regressions)
    claims = list(claim_targets or [])
    if min_geomean_drop_pct is not None:
        if (
            not isinstance(min_geomean_drop_pct, (int, float))
            or isinstance(min_geomean_drop_pct, bool)
            or not math.isfinite(min_geomean_drop_pct)
            or min_geomean_drop_pct <= 0
            or min_geomean_drop_pct >= 100
        ):
            raise ValueError(
                "perf_dashboard: invalid --min-geomean-drop-pct "
                f"{min_geomean_drop_pct!r}: must satisfy 0 < pct < 100"
            )
    snapshot_cells = snapshot.get("cells") or {}
    ref_cells = ref_snapshot.get("cells") or {}
    if not isinstance(snapshot_cells, dict) or not isinstance(ref_cells, dict):
        raise ValueError(
            "perf_dashboard: snapshot cells must be objects for claim "
            "verification"
        )
    verified: list[dict] = []
    for spec in claims:
        cell_key, min_drop = _parse_claim_spec(spec)
        resolved, curr_cell = _resolve_claim_cell(snapshot_cells, cell_key)
        _, prev_cell = _resolve_claim_cell(ref_cells, cell_key)
        if not isinstance(curr_cell, dict):
            raise ValueError(
                f"perf_dashboard: --claim-target cell {cell_key!r} missing "
                f"from snapshot {snapshot.get('id')!r}"
            )
        if not isinstance(prev_cell, dict):
            raise ValueError(
                f"perf_dashboard: --claim-target cell {cell_key!r} missing "
                f"from reference snapshot {ref_snapshot.get('id')!r}"
            )
        mode, prev_val, curr_val, best = _claim_cell_drop(curr_cell, prev_cell)
        if best < min_drop - _DROP_EPS_PCT:
            raise ValueError(
                f"perf_dashboard: --claim-target {resolved!r} did not move: "
                f"{prev_val} -> {curr_val} "
                f"(drop={best:.1f}% < required {min_drop:.1f}%) "
                "in --baseline-snapshot "
                f"{ref_snapshot.get('id')!r}; run JFR/firing-count "
                "diagnosis or route non-moving experiments to "
                "--ingest-ab --ab-verdict opt-in|reject"
            )
        verified.append(
            {
                "cell": resolved,
                "spec": spec,
                "mode": mode,
                "min_drop_pct": float(min_drop),
                "drop_pct": float(best),
            }
        )
    if min_geomean_drop_pct is not None:
        snapshot_warm = sum(
            1
            for entry in snapshot_cells.values()
            if isinstance(entry, dict)
            and _positive_number(entry.get("warm_ratio")) is not None
        )
        use_warm = snapshot_warm > 0
        ratio_key = "warm_ratio" if use_warm else "cold_ratio"
        curr_ratios: list[float] = []
        prev_ratios: list[float] = []
        for cell_id, curr_entry in snapshot_cells.items():
            if not isinstance(curr_entry, dict):
                continue
            prev_entry = ref_cells.get(cell_id)
            if not isinstance(prev_entry, dict):
                continue
            curr_ratio = _positive_number(curr_entry.get(ratio_key))
            prev_ratio = _positive_number(prev_entry.get(ratio_key))
            if curr_ratio is not None and prev_ratio is not None:
                curr_ratios.append(curr_ratio)
                prev_ratios.append(prev_ratio)
        curr_gm = safe_geomean(curr_ratios)
        prev_gm = safe_geomean(prev_ratios)
        if curr_gm is None or prev_gm is None:
            raise ValueError(
                "perf_dashboard: --min-geomean-drop-pct has no paired "
                f"{ratio_key} cells between snapshot "
                f"{snapshot.get('id')!r} and reference "
                f"{ref_snapshot.get('id')!r}; run JFR/firing-count "
                "diagnosis or route non-moving experiments to "
                "--ingest-ab --ab-verdict opt-in|reject"
            )
        gm_drop = (1.0 - curr_gm / prev_gm) * 100.0
        if gm_drop < float(min_geomean_drop_pct) - _DROP_EPS_PCT:
            raise ValueError(
                "perf_dashboard: paired geomean did not move: "
                f"{prev_gm} -> {curr_gm} "
                f"(drop={gm_drop:.2f}% < required "
                f"{float(min_geomean_drop_pct):.2f}%) in --baseline-snapshot "
                f"{ref_snapshot.get('id')!r}; run JFR/firing-count "
                "diagnosis or route non-moving experiments to "
                "--ingest-ab --ab-verdict opt-in|reject"
            )
        verified.append(
            {
                "cell": "*geomean*",
                "mode": ratio_key,
                "min_drop_pct": float(min_geomean_drop_pct),
                "drop_pct": float(gm_drop),
            }
        )
    # Sidecar abort-storm + allocation-spike propagation. Always active
    # whenever telemetry is present (outside allowed_cell_regressions).
    for cell_id, curr_entry in snapshot_cells.items():
        if not isinstance(curr_entry, dict):
            continue
        if _cell_is_allowed(cell_id, allowed_exact, allowed_bare):
            continue
        attempts = _nonnegative_count(curr_entry.get("spec_attempts"))
        aborts = _nonnegative_count(curr_entry.get("spec_aborts"))
        if (
            attempts is not None
            and aborts is not None
            and attempts >= 10_000
            and attempts > 0
            and aborts / attempts > 0.50
        ):
            pct = aborts / attempts * 100.0
            raise ValueError(
                "perf_dashboard: SPECULATION_ABORT_STORM on "
                f"{cell_id}: {aborts:g}/{attempts:g} ({pct:.1f}%) aborts "
                "in --baseline-snapshot "
                f"{ref_snapshot.get('id')!r}; inspect Ennals-Peyton "
                "Jones speculation fuel/guards before ingesting"
            )
        prev_entry = ref_cells.get(cell_id)
        if isinstance(prev_entry, dict):
            prev_alloc = _finite_cell_number(prev_entry.get("alloc_bytes"))
            curr_alloc = _finite_cell_number(curr_entry.get("alloc_bytes"))
            if (
                prev_alloc is not None
                and curr_alloc is not None
                and prev_alloc >= 65536
                and (curr_alloc / prev_alloc - 1.0) * 100.0 > 25.0 + 1e-9
            ):
                inc = (curr_alloc / prev_alloc - 1.0) * 100.0
                raise ValueError(
                    "perf_dashboard: ALLOCATION_SPIKE on "
                    f"{cell_id}: {prev_alloc:g} -> {curr_alloc:g} bytes "
                    f"(+{inc:.2f}% > max +25.00%) in --baseline-snapshot "
                    f"{ref_snapshot.get('id')!r}; inspect carrier "
                    "allocation buffering before ingesting"
                )
    # Phantom-breakthrough & survivor-bias guards: prevent native-denominator
    # inflation (e.g. Wave 25's -41.5% AM-vs-GM cold skew where jvm_cold_ms
    # rose +0.28% while native_cold_ms inflated +71%) or dropped slow cells
    # from manufacturing a fake geomean drop.
    guard_modes: list[tuple[str, str, str, str, bool]] = [
        ("warm", "warm_ratio", "jvm_warm_ms", "native_warm_ms",
         max_warm_cap is not None or min_geomean_drop_pct is not None),
        ("cold", "cold_ratio", "jvm_cold_ms", "native_cold_ms",
         max_cold_cap is not None or min_geomean_drop_pct is not None),
    ]
    for mode_name, r_key, j_key, n_key, guard_active in guard_modes:
        if not guard_active:
            continue
        curr_mode_count = sum(
            1 for entry in snapshot_cells.values()
            if isinstance(entry, dict)
            and _positive_number(entry.get(r_key)) is not None
        )
        if curr_mode_count == 0:
            continue
        prev_valid_ids = [
            cid for cid, pentry in sorted(ref_cells.items())
            if isinstance(pentry, dict)
            and _positive_number(pentry.get(r_key)) is not None
        ]
        if len(prev_valid_ids) >= 30:
            dropped = [
                cid for cid in prev_valid_ids
                if not _cell_is_allowed(cid, allowed_exact, allowed_bare)
                and _positive_number(
                    (snapshot_cells.get(cid) or {}).get(r_key)
                ) is None
            ]
            if dropped:
                raise ValueError(
                    "perf_dashboard: SURVIVOR_BIAS_CELL_LOSS on "
                    f"{mode_name}: {len(dropped)} previously paired cell(s) "
                    f"missing/unresolved ({', '.join(dropped[:5])}) vs "
                    f"--baseline-snapshot {ref_snapshot.get('id')!r} "
                    f"({len(prev_valid_ids)} -> {curr_mode_count} paired); "
                    "losing slow cells artificially lowers the geomean "
                    "(fix the cells or pass --allow-cell-regression)"
                )
        if not allow_native_rebaseline:
            r_curr, r_prev = [], []
            j_curr, j_prev = [], []
            n_curr, n_prev = [], []
            for cid, centry in snapshot_cells.items():
                if not isinstance(centry, dict):
                    continue
                pentry = ref_cells.get(cid)
                if not isinstance(pentry, dict):
                    continue
                cr = _positive_number(centry.get(r_key))
                pr = _positive_number(pentry.get(r_key))
                cj = _positive_number(centry.get(j_key))
                pj = _positive_number(pentry.get(j_key))
                cn = _positive_number(centry.get(n_key))
                pn = _positive_number(pentry.get(n_key))
                if None not in (cr, pr, cj, pj, cn, pn):
                    r_curr.append(cr)
                    r_prev.append(pr)
                    j_curr.append(cj)
                    j_prev.append(pj)
                    n_curr.append(cn)
                    n_prev.append(pn)
            if r_curr:
                cr_gm, pr_gm = safe_geomean(r_curr), safe_geomean(r_prev)
                cj_gm, pj_gm = safe_geomean(j_curr), safe_geomean(j_prev)
                cn_gm, pn_gm = safe_geomean(n_curr), safe_geomean(n_prev)
                if None not in (cr_gm, pr_gm, cj_gm, pj_gm, cn_gm, pn_gm):
                    ratio_drop_pct = (1.0 - cr_gm / pr_gm) * 100.0
                    jvm_drop_pct = (1.0 - cj_gm / pj_gm) * 100.0
                    native_shift_pct = (cn_gm / pn_gm - 1.0) * 100.0
                    if ratio_drop_pct >= 5.0 and (
                        native_shift_pct > 10.0 + 1e-9
                        or ratio_drop_pct - jvm_drop_pct > 5.0 + 1e-9
                    ):
                        raise ValueError(
                            "perf_dashboard: "
                            f"PHANTOM_BREAKTHROUGH_DENOMINATOR_SHIFT on "
                            f"{mode_name}: ratio geomean dropped "
                            f"{ratio_drop_pct:+.2f}% ({pr_gm:.4f}x -> "
                            f"{cr_gm:.4f}x) while direct {j_key} dropped "
                            f"only {jvm_drop_pct:+.2f}% ({pj_gm:.2f} -> "
                            f"{cj_gm:.2f} ms) because {n_key} shifted "
                            f"{native_shift_pct:+.2f}% in "
                            f"--baseline-snapshot {ref_snapshot.get('id')!r}; "
                            "verify --reuse-native-from or pass "
                            "--allow-native-rebaseline for an intentional "
                            "native baseline refresh"
                        )
    # Warm geomean collateral cap.
    if max_warm_cap is not None:
        curr_ratios, prev_ratios = _paired_geomeans(
            snapshot_cells, ref_cells, "warm_ratio")
        curr_gm = safe_geomean(curr_ratios)
        prev_gm = safe_geomean(prev_ratios)
        if curr_gm is not None and prev_gm is not None:
            pct_increase = (curr_gm / prev_gm - 1.0) * 100.0
            if pct_increase > max_warm_cap + 1e-9:
                raise ValueError(
                    "perf_dashboard: warm geomean collateral regression: "
                    f"{prev_gm:.4f} -> {curr_gm:.4f} "
                    f"(+{pct_increase:.2f}% > max +{max_warm_cap:.2f}%) "
                    "in --baseline-snapshot "
                    f"{ref_snapshot.get('id')!r}; exempt named cells with "
                    "--allow-cell-regression or fix the regression"
                )
    # Cold geomean collateral cap (only when >= 1 paired cold cell).
    if max_cold_cap is not None:
        curr_cold, prev_cold = _paired_geomeans(
            snapshot_cells, ref_cells, "cold_ratio")
        if curr_cold and prev_cold:
            curr_cold_gm = safe_geomean(curr_cold)
            prev_cold_gm = safe_geomean(prev_cold)
            if curr_cold_gm is not None and prev_cold_gm is not None:
                pct_increase = (
                    curr_cold_gm / prev_cold_gm - 1.0) * 100.0
                if pct_increase > max_cold_cap + 1e-9:
                    raise ValueError(
                        "perf_dashboard: cold geomean collateral "
                        "regression: "
                        f"{prev_cold_gm:.4f} -> {curr_cold_gm:.4f} "
                        f"(+{pct_increase:.2f}% > max "
                        f"+{max_cold_cap:.2f}%) in --baseline-snapshot "
                        f"{ref_snapshot.get('id')!r}; exempt named cells "
                        "with --allow-cell-regression or fix the regression"
                    )
    # Per-cell warm collateral cap (baseline jvm_warm_ms >= 5.0 ms;
    # both ratio and direct jvm_ms must exceed the cap when jvm_ms is
    # available, so native-denominator noise never false-trips).
    if max_cell_cap is not None:
        regressed: list[str] = []
        for cell_id, curr_cell in snapshot_cells.items():
            if not isinstance(curr_cell, dict):
                continue
            if _cell_is_allowed(cell_id, allowed_exact, allowed_bare):
                continue
            prev_cell = ref_cells.get(cell_id)
            if not isinstance(prev_cell, dict):
                continue
            curr_ratio = _positive_number(curr_cell.get("warm_ratio"))
            prev_ratio = _positive_number(prev_cell.get("warm_ratio"))
            if prev_ratio is None or curr_ratio is None:
                continue
            prev_ms = prev_cell.get("jvm_warm_ms")
            if (
                isinstance(prev_ms, bool)
                or not isinstance(prev_ms, (int, float))
                or not math.isfinite(prev_ms)
                or prev_ms < 5.0
            ):
                continue
            ratio_inc = (curr_ratio / prev_ratio - 1.0) * 100.0
            if ratio_inc <= max_cell_cap + 1e-9:
                continue
            curr_ms = _positive_number(curr_cell.get("jvm_warm_ms"))
            if curr_ms is not None:
                ms_inc = (curr_ms / prev_ms - 1.0) * 100.0
                if ms_inc <= max_cell_cap + 1e-9:
                    continue
                regressed.append(
                    f"{cell_id} (ratio +{ratio_inc:.2f}%, "
                    f"jvm_ms +{ms_inc:.2f}% > max +{max_cell_cap:.2f}%)"
                )
            else:
                regressed.append(
                    f"{cell_id} (ratio +{ratio_inc:.2f}% > max "
                    f"+{max_cell_cap:.2f}%)"
                )
        if regressed:
            raise ValueError(
                "perf_dashboard: per-cell warm collateral regression: "
                + "; ".join(regressed)
                + " in --baseline-snapshot "
                f"{ref_snapshot.get('id')!r}; exempt named cells with "
                "--allow-cell-regression (e.g. --allow-cell-regression "
                f"{regressed[0].split(' ')[0]}) or fix the regression"
            )
    method = snapshot.get("method")
    if not isinstance(method, dict):
        method = {}
        snapshot["method"] = method
    method["verified_claims"] = verified
    method["baseline_snapshot"] = ref_snapshot.get("id")
    return snapshot


def utc_now_iso() -> str:
    return (
        datetime.datetime.now(datetime.timezone.utc)
        .replace(microsecond=0)
        .isoformat()
        .replace("+00:00", "Z")
    )


# --------------------------------------------------------------------------
# Markdown rendering (docs/reports/PERF-DASHBOARD.md)
# --------------------------------------------------------------------------

_ASCII_WIDTH = 56
_ASCII_LO = 0.0  # log10(1x)
_ASCII_HI = _MAX_LOG10  # log10(2000x): 1201.46x sits above the 1000x tick


def _ascii_pos(ratio: float | None) -> int | None:
    if ratio is None or not math.isfinite(ratio) or ratio <= 0:
        return None
    frac = (math.log10(ratio) - _ASCII_LO) / (_ASCII_HI - _ASCII_LO)
    return max(0, min(_ASCII_WIDTH - 1, int(round(frac * (_ASCII_WIDTH - 1)))))


def ascii_log_chart(
    old: dict[str, dict[str, float | None]],
    new: dict[str, dict[str, float | None]],
    key: str = "warm_ratio",
    width: int = _ASCII_WIDTH,
) -> str:
    """One row per cell: ``○`` pre-wave vs ``●`` post-wave on a log axis."""
    global _ASCII_WIDTH
    saved, _ASCII_WIDTH = _ASCII_WIDTH, width
    try:
        tick_cells = [""] * width
        for tick in LOG_TICKS_MD:
            pos = _ascii_pos(tick)
            if pos is None:
                continue
            label = fmt_ratio(tick)
            if pos + len(label) > width:
                continue
            if any(tick_cells[pos + i] != "" for i in range(len(label))):
                continue
            for i, ch in enumerate(label):
                tick_cells[pos + i] = ch
        lines = [
            "parity 1x at `|`; ticks: " + " ".join(fmt_ratio(t) for t in LOG_TICKS_MD),
            " " * 34 + "|" + "".join(tick_cells),
        ]
        cell_ids = sorted(
            set(old) | set(new),
            key=lambda c: (
                -float(
                    new.get(c, {}).get(key)
                    or old.get(c, {}).get(key)
                    or 0.0
                ),
                c,
            ),
        )
        for cell_id in cell_ids:
            old_ratio = old.get(cell_id, {}).get(key)
            new_ratio = new.get(cell_id, {}).get(key)
            old_ratio = (
                float(old_ratio)
                if isinstance(old_ratio, (int, float)) and old_ratio > 0
                else None
            )
            new_ratio = (
                float(new_ratio)
                if isinstance(new_ratio, (int, float)) and new_ratio > 0
                else None
            )
            old_jvm = _opt_positive_ms(old.get(cell_id, {}).get("jvm_warm_ms"))
            new_jvm = _opt_positive_ms(new.get(cell_id, {}).get("jvm_warm_ms"))
            bar = ["-"] * width
            bar[0] = "|"
            pos_old = _ascii_pos(old_ratio)
            pos_new = _ascii_pos(new_ratio)
            if pos_old is not None and pos_new is not None and pos_old == pos_new:
                bar[pos_old] = "◉"
            else:
                if pos_old is not None:
                    bar[pos_old] = "○"
                if pos_new is not None:
                    bar[pos_new] = "●"
            ratio_gain = (
                f"{old_ratio / new_ratio:.2f}x"
                if old_ratio and new_ratio
                else "n/a"
            )
            jvm_speedup = (
                f"{old_jvm / new_jvm:.2f}x"
                if old_jvm and new_jvm
                else "n/a"
            )
            lines.append(
                f"{cell_id:34s} |{''.join(bar)}| "
                f"{fmt_ratio(old_ratio):>8s} → {fmt_ratio(new_ratio):>8s} "
                f"(ratio gain {ratio_gain}, JVM time {jvm_speedup})"
            )
        return "\n".join(lines)
    finally:
        _ASCII_WIDTH = saved


def _snapshot_noisy(snap: dict) -> bool:
    """Snapshot-level host-noise verdict: stored flag or recompute.

    An explicit boolean ``noisy_host`` is honored directly; the recompute
    from ``max_loadavg_1m``/``ncpu`` covers only snapshots that predate
    the flag (absent or ``None``).
    """
    noisy = snap.get("noisy_host")
    if isinstance(noisy, bool):
        return noisy
    return snapshot_is_noisy(snap.get("ncpu"), snap.get("max_loadavg_1m"))


def host_provenance_lines(snapshots: list[dict]) -> list[str]:
    """Per-snapshot host/noise lines (empty when no host data)."""
    lines = []
    for snap in snapshots:
        host = snap.get("host")
        ncpu = snap.get("ncpu")
        max_load = snap.get("max_loadavg_1m")
        if host is None and ncpu is None and max_load is None:
            continue
        parts = [f"`{snap.get('id')}`: host `{host or 'unknown'}`"]
        if isinstance(ncpu, (int, float)) and not isinstance(ncpu, bool):
            parts.append(f"ncpu={ncpu:g}")
        if isinstance(max_load, (int, float)) and not isinstance(max_load, bool):
            parts.append(f"max_loadavg_1m={max_load:.2f}")
        if _snapshot_noisy(snap):
            parts.append("**[NOISY-HOST]**")
        lines.append("- " + ", ".join(parts))
    return lines


def host_provenance_html_items(snapshots: list[dict]) -> list[str]:
    """Per-snapshot host/noise list items (empty when no host data)."""
    items = []
    for snap in snapshots:
        host = snap.get("host")
        ncpu = snap.get("ncpu")
        max_load = snap.get("max_loadavg_1m")
        if host is None and ncpu is None and max_load is None:
            continue
        bits = [
            f"<code>{xml_escape(str(snap.get('id')))}</code>: "
            f"host <code>{xml_escape(str(host or 'unknown'))}</code>"
        ]
        if isinstance(ncpu, (int, float)) and not isinstance(ncpu, bool):
            bits.append(f"ncpu={ncpu:g}")
        if isinstance(max_load, (int, float)) and not isinstance(max_load, bool):
            bits.append(f"max_loadavg_1m={max_load:.2f}")
        if _snapshot_noisy(snap):
            bits.append("<strong>[NOISY-HOST]</strong>")
        items.append("<li>" + ", ".join(bits) + "</li>")
    return items


def _mermaid_short(cell_id: str) -> str:
    family, _, variant = cell_id.partition(":")
    return family if variant == "default" else cell_id


def mermaid_trend_chart(snapshots: list[dict]) -> str:
    """Longitudinal log10 geomean trend as a mermaid xychart-beta block.

    Every ``line [...]`` series holds strictly numeric floats: a series is
    emitted only when all its snapshots have numeric values, so no ``null``
    token ever reaches the ``xychart-beta`` grammar. Visible x-axis labels
    use ultra-short ``wave-N`` display names; full ids live in the
    Snapshots provenance table.
    """
    labels = snapshot_short_labels(snapshots)
    warm = [
        (s.get("suite_summary") or {}).get("log10_geomean_warm_ratio") for s in snapshots
    ]
    cold = [
        (s.get("suite_summary") or {}).get("log10_geomean_cold_ratio") for s in snapshots
    ]
    series: list[tuple[str, list[float]]] = []
    if warm and all(isinstance(v, (int, float)) for v in warm):
        series.append(("Temurin 25 warm", [float(v) for v in warm]))
    if cold and all(isinstance(v, (int, float)) for v in cold):
        series.append(("Temurin 25 cold", [float(v) for v in cold]))
    has_mb = any(
        isinstance(s, dict) and snapshot_has_multibackend(s) for s in snapshots
    )
    sparse_notes: list[str] = []
    if has_mb:
        for summary_key, _backend, label, _dashed in _MULTIBACKEND_TREND_SERIES:
            if summary_key in ("suite_warm", "suite_cold"):
                continue
            mb_vals = [_multibackend_series_value(s, summary_key) for s in snapshots]
            present = [(i, v) for i, v in enumerate(mb_vals) if isinstance(v, float)]
            if not present:
                continue
            if len(present) == len(snapshots):
                series.append((label, [math.log10(v) for _, v in present]))
            else:
                last_idx, last_val = present[-1]
                cells_txt = _multibackend_series_cells(snapshots[last_idx], summary_key)
                sparse_notes.append(
                    f"{label} `{fmt_ratio(last_val)}` "
                    f"(`log10 {math.log10(last_val):+.3f}`, {cells_txt}"
                    f"{_cells_tooltip_noun(cells_txt)} "
                    f"@ `{labels[last_idx]}`)"
                )
    nums = [v for _, vals in series for v in vals]
    if not nums:
        return "```mermaid\nxychart-beta\n    title \"no paired data\"\n```"
    lo = min(0.0, math.floor(min(nums) * 2) / 2)
    hi = math.ceil(max(nums) * 2) / 2 + 0.5
    lines = [
        "```mermaid",
        "xychart-beta",
        '    title "Managed/Native geomean ratio trend (log10; parity = 0.0)"',
        "    x-axis [" + ", ".join(f'"{l}"' for l in labels) + "]",
        f'    y-axis "log10(Target/Native)" {lo:.1f} --> {hi:.1f}',
    ]
    for _, vals in series:
        lines.append("    line [" + ", ".join(f"{v:.3f}" for v in vals) + "]")
    lines.append("```")
    names = ", ".join(f"{i + 1}={name}" for i, (name, _) in enumerate(series))
    if names:
        lines.append(f"_Lines in order: {names}._")
    if sparse_notes:
        lines.append(
            "_Additional multi-backend longitudinal points (plotted on the "
            "interactive SVG trend chart): " + "; ".join(sparse_notes) + "._"
        )
    return "\n".join(lines)


def mermaid_cell_chart(
    old: dict[str, dict[str, float | None]],
    new: dict[str, dict[str, float | None]],
    old_label: str,
    new_label: str,
    key: str = "warm_ratio",
) -> str:
    """Per-cell log10 comparison as a mermaid xychart-beta block.

    Only cells with a valid numeric ratio in BOTH snapshots are plotted, so
    every ``bar [...]`` array holds strictly numeric floats and no ``null``
    token ever reaches the ``xychart-beta`` grammar. Unpaired/unresolved
    cells are listed in a note below the block. Header labels use
    ultra-short ``wave-N`` display names.
    """
    old_label = short_wave_label(str(old_label))
    new_label = short_wave_label(str(new_label))
    paired: list[str] = []
    unpaired: list[str] = []
    for cell_id in sorted(set(old) | set(new)):
        old_ratio = old.get(cell_id, {}).get(key)
        new_ratio = new.get(cell_id, {}).get(key)
        if (
            isinstance(old_ratio, (int, float))
            and old_ratio > 0
            and isinstance(new_ratio, (int, float))
            and new_ratio > 0
        ):
            paired.append(cell_id)
        else:
            unpaired.append(cell_id)
    if not paired:
        return "```mermaid\nxychart-beta\n    title \"no paired data\"\n```"
    old_vals = [math.log10(float(old[cell_id][key])) for cell_id in paired]
    new_vals = [math.log10(float(new[cell_id][key])) for cell_id in paired]
    nums = old_vals + new_vals
    lo = math.floor(min(nums))
    hi = math.ceil(max(nums))
    lines = [
        "```mermaid",
        "xychart-beta",
        f'    title "Per-cell log10(Target/Native) warm: {old_label} vs {new_label}"',
        "    x-axis [" + ", ".join(f'"{_mermaid_short(c)}"' for c in paired) + "]",
        f'    y-axis "log10 ratio" {lo} --> {hi}',
        "    bar [" + ", ".join(f"{v:.3f}" for v in old_vals) + "]",
        "    bar [" + ", ".join(f"{v:.3f}" for v in new_vals) + "]",
        "```",
    ]
    if unpaired:
        lines.append("")
        lines.append(
            f"_Unpaired/unresolved cells excluded from the chart "
            f"({len(unpaired)}): "
            + ", ".join(f"`{c}`" for c in unpaired)
            + "._"
        )
    return "\n".join(lines)


def _opt_positive_ms(value: object) -> float | None:
    """Optional millisecond value; non-positive/non-numeric -> None."""
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        return None
    if not math.isfinite(value) or value <= 0:
        return None
    return float(value)


def comparison_rows(
    old: dict[str, dict[str, float | None]],
    new: dict[str, dict[str, float | None]],
) -> list[dict]:
    """Per-cell pre -> post comparison records (warm ratios).

    ``ratio_gain`` (``pre_ratio / post_ratio``) measures the improvement in
    the JVM/Native ratio, while ``jvm_time_speedup``
    (``pre_jvm_ms / post_jvm_ms``) measures the absolute JVM wall-time
    speedup; the two differ whenever the native baseline also shifts between
    runs (INV-TEST-002). ``speedup`` is kept as an alias of ``ratio_gain``.
    """
    rows = []
    for cell_id in sorted(set(old) | set(new)):
        old_ratio = old.get(cell_id, {}).get("warm_ratio")
        new_ratio = new.get(cell_id, {}).get("warm_ratio")
        old_ratio = (
            float(old_ratio)
            if isinstance(old_ratio, (int, float)) and old_ratio > 0
            else None
        )
        new_ratio = (
            float(new_ratio)
            if isinstance(new_ratio, (int, float)) and new_ratio > 0
            else None
        )
        old_entry = old.get(cell_id, {})
        new_entry = new.get(cell_id, {})
        old_jvm_ms = _opt_positive_ms(old_entry.get("jvm_warm_ms"))
        new_jvm_ms = _opt_positive_ms(new_entry.get("jvm_warm_ms"))
        ratio_gain = (
            (old_ratio / new_ratio)
            if old_ratio and new_ratio
            else None
        )
        jvm_time_speedup = (
            (old_jvm_ms / new_jvm_ms)
            if old_jvm_ms and new_jvm_ms
            else None
        )
        log_delta = (
            (math.log10(new_ratio) - math.log10(old_ratio))
            if old_ratio and new_ratio
            else None
        )
        rows.append(
            {
                "cell": cell_id,
                "old_native_ms": old_entry.get("native_warm_ms"),
                "old_jvm_ms": old_entry.get("jvm_warm_ms"),
                "old_ratio": old_ratio,
                "new_native_ms": new_entry.get("native_warm_ms"),
                "new_jvm_ms": new_entry.get("jvm_warm_ms"),
                "new_ratio": new_ratio,
                "ratio_gain": ratio_gain,
                "jvm_time_speedup": jvm_time_speedup,
                "speedup": ratio_gain,
                "log10_delta": log_delta,
            }
        )
    rows.sort(
        key=lambda r: (
            r["ratio_gain"] is None,
            -(r["ratio_gain"] or 0.0),
            r["cell"],
        )
    )
    return rows


def render_markdown(history: dict) -> str:
    """Render the full PERF-DASHBOARD.md from the history ledger."""
    snapshots = history.get("snapshots", [])
    out = [
        "# Managed/Native Performance Dashboard (log10 scale)",
        "",
        "_All ratio axes are `log10(Target/Native)`: parity `1x` is `0.0`, "
        "`10x` is `1.0`, `100x` is `2.0`. Both `1.5x` and `800x` cells stay "
        "legible on the same chart._",
        "",
        "## Snapshots",
        "",
        "| Snapshot | Timestamp (UTC) | Commit | Label | Paired warm cells | "
        "Warm geomean | log10 | Cold geomean |",
        "| --- | --- | --- | --- | --- | --- | --- | --- |",
    ]
    for snap in snapshots:
        summary = snap.get("suite_summary", {})
        out.append(
            f"| `{snap.get('id')}` | {snap.get('timestamp')} | "
            f"`{snap.get('commit')}` | {snap.get('label')} | "
            f"{summary.get('paired_cells')} | "
            f"{fmt_ratio(summary.get('geomean_warm_ratio'))} | "
            f"{fmt_log10(summary.get('log10_geomean_warm_ratio'))} | "
            f"{fmt_ratio(summary.get('geomean_cold_ratio'))} |"
        )
    provenance = host_provenance_lines(snapshots)
    if provenance:
        out += [
            "<details>",
            f"<summary><strong>Host provenance</strong> "
            f"({len(provenance)} snapshots)</summary>",
            "",
            "## Host provenance",
            "",
            *provenance,
            "",
            "</details>",
            "",
        ]
    out += ["", "## Longitudinal trend (log10 geomean)", "", mermaid_trend_chart(snapshots), ""]
    kpi_md = render_nofib_speed_kpi_markdown(snapshots)
    if kpi_md:
        out += [kpi_md, ""]
    compute_aot_md = render_nofib_compute_aot_markdown(snapshots)
    if compute_aot_md:
        out += [compute_aot_md, ""]
    per_wave_md = render_per_wave_markdown(snapshots)
    if per_wave_md:
        out += [per_wave_md, ""]
    if len(snapshots) >= 2:
        old, new = snapshots[0], snapshots[-1]
        old_summary = old.get("suite_summary", {})
        new_summary = new.get("suite_summary", {})
        old_geo = old_summary.get("geomean_warm_ratio")
        new_geo = new_summary.get("geomean_warm_ratio")
        out += ["## Executive summary", ""]
        if old_geo and new_geo:
            factor = old_geo / new_geo
            out += [
                f"Warm-jit JVM/Native geomean ratio: {fmt_ratio(old_geo)} → "
                f"{fmt_ratio(new_geo)} ({factor:.2f}x ratio improvement, "
                f"log10 Δ {math.log10(new_geo) - math.log10(old_geo):+.3f}). "
                f"(`{old.get('id')}` @ `{old.get('commit')}` → "
                f"`{new.get('id')}` @ `{new.get('commit')}`). "
                f"Ratio gain (×) = `pre_ratio / post_ratio`; JVM time "
                f"speedup (×) = `pre_jvm_ms / post_jvm_ms` (see per-cell "
                f"table; the two differ when the native baseline shifts).",
                "",
            ]
        common = common_subset_geomean(
            old.get("cells", {}), new.get("cells", {}), "warm_ratio")
        if common is not None:
            out += [
                f"Common-subset ({common[0]}/{common[0]}, apples-to-apples "
                f"wave-over-wave): {fmt_ratio(common[1])} → "
                f"{fmt_ratio(common[2])}.",
                "",
            ]
        else:
            out += ["Warm-jit geomean unavailable for one endpoint.", ""]
        old_cells = old.get("cells", {})
        new_cells = new.get("cells", {})
        out += [
            "## Log-scale cell chart (warm ratios; ○ pre, ● post)",
            "",
            "```",
            ascii_log_chart(old_cells, new_cells),
            "```",
            "",
            "## Per-cell log10 comparison (mermaid)",
            "",
            mermaid_cell_chart(
                old_cells, new_cells, old.get("id", ""), new.get("id", "")
            ),
            "",
            "## Per-cell comparison (pre → post)",
            "",
            "| Cell | Pre native ms | Pre JVM ms | Pre ratio | Post native ms | "
            "Post JVM ms | Post ratio | Ratio gain (×) | JVM time speedup (×) "
            "| log10 Δ |",
            "| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |",
        ]
        for row in comparison_rows(old_cells, new_cells):
            gain_txt = (
                "%.2fx" % row["ratio_gain"] if row["ratio_gain"] else "n/a"
            )
            jvm_txt = (
                "%.2fx" % row["jvm_time_speedup"]
                if row["jvm_time_speedup"]
                else "n/a"
            )
            delta_txt = (
                "%+.3f" % row["log10_delta"]
                if row["log10_delta"] is not None
                else "n/a"
            )
            out.append(
                f"| `{row['cell']}` | {fmt_ms(row['old_native_ms'])} | "
                f"{fmt_ms(row['old_jvm_ms'])} | {fmt_ratio(row['old_ratio'])} | "
                f"{fmt_ms(row['new_native_ms'])} | {fmt_ms(row['new_jvm_ms'])} | "
                f"{fmt_ratio(row['new_ratio'])} | "
                f"{gain_txt} | "
                f"{jvm_txt} | "
                f"{delta_txt} |"
            )
        out += [""]
    if snapshots:
        out += [render_tier4_split_markdown(snapshots[-1])]
    nofib_md = render_nofib_unified_markdown(snapshots)
    if nofib_md:
        out += [nofib_md, ""]
    strat_md = render_nofib_stratified_markdown(snapshots)
    if strat_md:
        out += [strat_md, ""]
    if DEFAULT_SCALING_JSON.exists() and scaling_section_wanted(snapshots):
        scaling_md = render_nofib_scaling_gated_md(
            snapshots[-1], load_nofib_scaling_data(DEFAULT_SCALING_JSON)
        )
        if scaling_md:
            out += [scaling_md, ""]
    multibackend_md = render_multibackend_markdown(history)
    if multibackend_md:
        out += [multibackend_md, ""]
    ab_md = render_ab_markdown(history.get("ab_experiments") or [])
    if ab_md:
        out += [ab_md, ""]
    out += [
        "## Method",
        "",
        "- Warm cells: paired geometric mean `JVM ms / native ms` with "
        "block-bootstrap CIs from `run_native_vs_jvm_bench.py`; cold cells: "
        "fresh-process medians.",
        "- `Ratio gain (×)` = `pre_ratio / post_ratio`; "
        "`JVM time speedup (×)` = `pre_jvm_ms / post_jvm_ms`. They differ "
        "when the native baseline shifts between runs.",
        "- `n/a`, `unresolved`, zero/negative runtimes and oracle-failed cells "
        "are excluded from every mean and log computation.",
        "- Longitudinal wave snapshots require `--tier all` (39 cells "
        "including Tier-4 `json-parse-render`); partial `--tier 1,2,3` "
        "ingests are rejected unless `--allow-partial-tier` is passed.",
        "- `--reuse-native-from` preserves per-fork `native_fork_ns` / "
        "`native_geomean_ns` (never substituting the arithmetic-mean "
        "`native_mean_ns` into geometric-mean ratios) and keeps sub-tick "
        "`0 ns` cells (`bignum-arith-show:sentinel-t22671`) `unresolved`.",
        "- `nofib_summary` is strictly Temurin (`jvm_variant == "
        "\"temurin\"`); GraalVM NoFib JSONs use "
        "`--ingest-graal-nofib-json` (`graal_nofib_summary`).",
        "- NoFib compute vs AOT/startup split (Lane 105): "
        "`inner_geomean_ratio` (pure Haskell compute, excl. JVM/AOT "
        "startup) and the top-level `aot` block (`aot_train_ms`, "
        "`aot_cache_bytes`, `aot_cache_hit`) are listed SEPARATELY from "
        "the wall-clock geomean; AOT training is never in perf timings. "
        "Pre-split snapshots render `— (pre-split wall only)`.",
        "- Canonical NoFib slots are strictly `fast`: `norm`/`slow` runs "
        "are rejected from `nofib_summary` / `graal_nofib_summary` and "
        "ingest via `--ingest-nofib-norm-json` / `--ingest-nofib-slow-json` "
        "(`nofib_norm_summary` / `nofib_slow_summary`) and the GraalVM "
        "equivalents; per-benchmark `native_ms` / `jvm_ms` medians ride "
        "along for startup-cancelled marginal slopes.",
        "- Longitudinal `post-wave*` snapshots require `--claim-target "
        "<cell>[:<min_drop_pct>]` (default `>= 15%` drop on the wave's "
        "named sentinel cell) or `--min-geomean-drop-pct <pct>` (unless "
        "`--allow-plumbing-stage` is explicitly authorized); non-moving "
        "experiments belong in `--ingest-ab` (`opt-in` / `reject`).",
        "- Collateral regression caps ride along on every longitudinal "
        "`post-wave*` ingest (`--allow-plumbing-stage` opts out): paired "
        "warm geomean `+2%`, paired cold geomean `+5%`, per-cell warm "
        "`+25%` (baseline `jvm_warm_ms >= 5.0` ms, ratio *and* direct "
        "`jvm_ms` must both exceed the cap; `--allow-cell-regression "
        "<cell>` exempts named cells, recorded in "
        "`snapshot[\"method\"][\"allowed_cell_regressions\"]`).",
        "- Sidecar `SPECULATION_ABORT_STORM` (`spec_attempts >= 10000` "
        "with `> 50%` aborts) and `ALLOCATION_SPIKE` (`>= 65536` bytes "
        "baseline rising `> 25%`) guards run on every ingest carrying "
        "`BenchLauncher` sidecar telemetry; `RtsSwitchPoints` state is "
        "recorded per fork (`switch_points`, `sp_single_fiber_unbounded`).",
        "- Guest fast-path floors are scanned from `.class` bytecode by "
        "`scripts/audit_jar_fastpaths.py` (`$direct` / `$pure` / "
        "`$pureRec` / `$unboxed` / `$jvmDirect` / `$sdirect` methods plus "
        "`ImportBootstrap` / `ApplyBootstrap` / `LinkerCondyBootstrap` "
        "constant-pool references).",
        "- Longitudinal wave and NoFib ingests enforce host consistency "
        "against the canonical wave host (`aarch64-darwin-3`) unless "
        "`--allow-cross-host` is explicitly passed.",
        "- Chart scale is `log10` (`docs/reports/perf-history.json`, "
        f"`schema_version={SCHEMA_VERSION}`).",
        "",
    ]
    if history_has_multibackend(history):
        out += [
            "## Method (multi-backend)",
            "",
            "- Non-JVM backends (`CoreCLR 10`, `R2R`, `NativeAOT`, "
            "`LLVM Phase B`) ingest via `--ingest-clr-bench-json`, "
            "`--ingest-clr-aot-bench-json`, `--ingest-llvm-bench-json` "
            "with per-backend `runtime` tokens; partial subsets require "
            "`--allow-partial-backend-cells` (the JVM `--tier all` "
            "guardrail is unchanged).",
            "- Per-backend summaries (`clr_net10_warm`, `clr_net10_cold`, "
            "`clr_r2r_cold`, `clr_nativeaot_warm`, `clr_nativeaot_cold`, "
            "`llvm_phaseb_warm`) average only resolved cells; the "
            "head-to-head table re-averages every backend over the exact "
            "intersection of cells present on all of them.",
            "- `INV-TEST-004`: every non-JVM bench/NoFib ingest is gated "
            "on cryptographic same-source `.hs` provenance "
            "(`provenance_mode: canonical-hs-pipeline` with per-cell "
            "`canonical_source_sha256`, identical argv, byte-identical "
            "stdout, and a passing 2-seed canary). Hand-emitted "
            "synthetic kernel corpora (`*LiveWasiEmitter*`, "
            "`*LiveKernels*`, `*ExpandedCorpus*`, `*LiveBenchCorpus*`) "
            "are quarantined to `synthetic_kernel_archive` and render "
            f"`{QUARANTINE_TEXT}` in the head-to-head table, never as "
            "comparable compiler ratios.",
            "",
        ]
    return "\n".join(out) + ""


# --------------------------------------------------------------------------
# HTML rendering (docs/reports/perf-dashboard.html)
# --------------------------------------------------------------------------

_HTML_CSS = """
:root { color-scheme: light; }
body { font-family: system-ui, -apple-system, "Segoe UI", sans-serif;
  color: var(--text-primary); background: var(--bg-page); margin: 0; line-height: 1.5; }
[data-theme="dark"] body { color-scheme: dark; }
[data-theme="dark"] h2 { border-bottom-color: var(--border-hairline); }
[data-theme="dark"] p.sub, [data-theme="dark"] .legend { color: var(--text-muted); }
[data-theme="dark"] th, [data-theme="dark"] td { border-color: var(--border-hairline); }
[data-theme="dark"] th { background: var(--bg-subtle); color: var(--text-primary); }
[data-theme="dark"] td { color: var(--text-primary); }
[data-theme="dark"] details.fold-section { background: var(--bg-surface); border-color: var(--border-hairline); }
[data-theme="dark"] details.fold-section > summary { color: var(--text-primary); }
[data-theme="dark"] details.fold-section[open] > summary { border-bottom-color: var(--border-hairline); }
[data-theme="dark"] code { background: var(--bg-subtle); color: var(--text-primary); }
main { padding: 20px 24px 36px; box-sizing: border-box; }
main > :not(.ab-table-wrap) { max-width: 1440px; margin-left: auto;
  margin-right: auto; box-sizing: border-box; }
main > svg { display: block; width: 100%; height: auto; }
h1 { font-size: 22px; font-weight: 700; letter-spacing: -0.015em; margin-top: 0; margin-bottom: 4px; }
h2 { font-size: 1.2rem; margin-top: 36px; border-bottom: 1px solid #e5e7eb;
  padding-bottom: 6px; }
p.sub { color: var(--text-muted); font-size: 13px; margin-top: 0; }
table { border-collapse: collapse; width: 100%; font-size: 0.85rem; }
th, td { border: 1px solid #e5e7eb; padding: 4px 8px; text-align: right; }
th:first-child, td:first-child { text-align: left; }
th { background: #f3f4f6; }
.ab-table-wrap { max-width: 1760px; width: 100%; margin: 16px auto; }
table.ab-table { width: 100%; margin: 0 auto; }
table.ab-table { max-width: 1280px; table-layout: fixed; }
table.ab-table col.ab-col-slot { width: 25%; }
table.ab-table th, table.ab-table td { vertical-align: top; padding: 8px 12px;
  overflow-wrap: anywhere; }
table.ab-table th.col-left, table.ab-table td.col-left { text-align: left; }
table.ab-table th.col-center, table.ab-table td.col-center { text-align: center; }
table.ab-table tbody.ab-entry { border-top: 2px solid #cbd5e1; }
table.ab-table tbody.ab-entry:nth-of-type(even) td.ab-exp,
table.ab-table tbody.ab-entry:nth-of-type(even) td.ab-commit,
table.ab-table tbody.ab-entry:nth-of-type(even) td.ab-verdict { background: #f8fafc; }
table.ab-table td.ab-exp { text-align: left; font-weight: 600; background: #fcfcfd; }
table.ab-table td.ab-exp .ab-title { cursor: help;
  border-bottom: 1px dotted #94a3b8; }
table.ab-table td.ab-commit, table.ab-table td.ab-verdict { background: #fcfcfd; }
table.ab-table td.ab-metric { text-align: left; background: #ffffff; }
table.ab-table td.ab-reconsider { text-align: left; background: #fafaf9; color: #374151; }
table.ab-table td.ab-notes { text-align: left; background: #ffffff; color: #374151; }
.ab-field-label { display: block; font-size: 0.70rem; font-weight: 600;
  text-transform: uppercase; letter-spacing: 0.04em; color: #6b7280;
  margin-bottom: 3px; }
.ab-inline-label { display: inline; font-size: 0.72rem; font-weight: 600;
  text-transform: uppercase; letter-spacing: 0.04em; color: #6b7280;
  margin-right: 6px; }
.ab-drift-badge { position: relative; display: inline-block; cursor: help;
  background: #fef3c7; color: #92400e; padding: 1px 6px; border-radius: 4px;
  font-size: 0.76rem; margin-top: 3px; border: 1px solid #fde68a; }
.ab-drift-popover { display: none; position: absolute; left: 0; top: calc(100% + 4px);
  z-index: 30; min-width: 240px; max-width: 420px; width: max-content;
  background: #1f2937; color: #f9fafb; padding: 8px 10px; border-radius: 6px;
  box-shadow: 0 8px 20px rgba(0, 0, 0, 0.22); font-size: 0.76rem;
  font-weight: 400; line-height: 1.45; white-space: normal; text-align: left; }
.ab-drift-popover code { background: rgba(255, 255, 255, 0.14); color: #fde68a; }
table.ab-table tr.ab-row-metrics td:last-child .ab-drift-popover { left: auto; right: 0; }
.ab-drift-badge:hover .ab-drift-popover,
.ab-drift-badge:focus .ab-drift-popover,
.ab-drift-badge:focus-within .ab-drift-popover { display: block; }
.num { font-variant-numeric: tabular-nums; }
svg text { font-family: system-ui, sans-serif; }
.legend { font-size: 0.85rem; color: #4b5563; }
.swatch { display: inline-block; width: 12px; height: 12px; border-radius: 50%;
  margin: 0 4px -1px 12px; }
.cohort-pill { display: inline-block; padding: 2px 10px; border-radius: 999px;
  font-size: 0.8rem; font-weight: 600; border: 1px solid; margin-left: 8px;
  vertical-align: middle; }
.cohort-same { background: #dcfce7; color: #14532d; border-color: #16a34a; }
.cohort-mixed { background: #fef3c7; color: #92400e; border-color: #d97706; }
[data-theme="dark"] .cohort-same { background: #14532d; color: #dcfce7;
  border-color: #22c55e; }
[data-theme="dark"] .cohort-mixed { background: #78350f; color: #fde68a;
  border-color: #d97706; }
details.fold-section { margin: 14px auto; border: 1px solid #e5e7eb;
  border-radius: 6px; padding: 8px 14px; background: #f9fafb; }
details.fold-section > summary { cursor: pointer; font-weight: 600;
  font-size: 0.98rem; color: #1f2937; padding: 2px 0; }
details.fold-section[open] > summary { margin-bottom: 10px;
  border-bottom: 1px solid #e5e7eb; padding-bottom: 6px; }
details.fold-section h2 { margin-top: 8px; }
code { font-family: ui-monospace, SFMono-Regular, Menlo, monospace; font-size: 0.88em; background: #f3f4f6; padding: 1px 4px; border-radius: 3px; }
"""


# Non-Temurin warm backend markers plotted on Chart 2 (svg_dumbbell), with
# small vertical track offsets (px) so coincident ratios stay distinct and
# individually hoverable.
_DUMBBELL_EXTRA_BACKENDS: tuple[tuple[str, float], ...] = (
    ("graalvm", -4.0),
    ("clr_net10", 4.0),
    ("clr_nativeaot", 5.5),
    ("wasmgc_wasmtime47", -2.5),
    ("llvm_phaseb", 2.5),
)

# Per-cell Y-axis coverage columns on Chart 2: (backend id, 1-char header,
# cell warm-ratio key).
_DUMBBELL_COVERAGE_COLS: tuple[tuple[str, str, str], ...] = (
    ("temurin", "T", "warm_ratio"),
    ("graalvm", "G", "graalvm_warm_ratio"),
    ("clr_net10", "C", "clr_net10_warm_ratio"),
    ("clr_nativeaot", "A", "clr_nativeaot_warm_ratio"),
    ("wasmgc_wasmtime47", "W", "wasmgc_wasmtime47_warm_ratio"),
    ("llvm_phaseb", "L", "llvm_phaseb_warm_ratio"),
)

# Coverage-dot states on Chart 2's single left-hand ``T G C A W L``
# column: every ``(cell, backend)`` renders exactly one of measured
# (filled), failed/blocked (hollow, ``backend_failures`` record present),
# or not yet run (faint). There is no right-hand rail.
def _dumbbell_coverage_cols(new: dict) -> list[tuple[str, str, str]]:
    """Coverage backends to render for Chart 2, else ``[]``.

    A backend column renders when the post snapshot carries a positive
    finite warm ratio for it on any cell or any persisted
    ``backend_failures`` why-not record; JVM-only histories without
    failures render byte-identically to before (no columns beyond the
    log axis itself — see :func:`svg_dumbbell`).
    """
    if not isinstance(new, dict):
        return []
    cols: list[tuple[str, str, str]] = []
    for backend, short_code, rkey in _DUMBBELL_COVERAGE_COLS:
        has_ratio = any(
            isinstance(entry, dict)
            and isinstance(entry.get(rkey), (int, float))
            and not isinstance(entry.get(rkey), bool)
            and math.isfinite(entry.get(rkey))
            and entry.get(rkey) > 0
            for entry in new.values()
        )
        if has_ratio:
            cols.append((backend, short_code, rkey))
            continue
        has_failure = any(
            backend_why_not(entry, backend) is not None
            for entry in new.values()
        )
        if has_failure:
            cols.append((backend, short_code, rkey))
    return cols


def _coverage_dot_title(entry: dict, backend: str, cell_id: str) -> str:
    """HTML-escaped hover title for one coverage dot."""
    info = BACKENDS[backend]
    label = xml_escape(info["label"])
    cell = xml_escape(str(cell_id))
    record = backend_why_not(entry, backend)
    if isinstance(record, dict):
        status = str(record.get("status") or "failed").strip() or "failed"
        reason = record.get("reason")
        reason_text = str(reason).strip() if reason is not None else ""
        if reason_text:
            return (
                f"{label} \u00b7 {cell}: "
                f"{xml_escape(status)} \u2014 {xml_escape(reason_text)}"
            )
        return f"{label} \u00b7 {cell}: {xml_escape(status)}"
    return f"{label} \u00b7 {cell}: not yet run on this snapshot"


def _fail_rail_title(entry: dict, backend: str, cell_id: str) -> str:
    """Deprecated alias of :func:`_coverage_dot_title` (rail removed)."""
    return _coverage_dot_title(entry, backend, cell_id)


def _cell_warm_ratios(entry: object) -> list[float]:
    """Positive finite warm ratios on *entry* across Temurin + extra backends."""
    if not isinstance(entry, dict):
        return []
    out: list[float] = []
    keys = ["warm_ratio"] + [
        f"{backend}_warm_ratio" for backend, _ in _DUMBBELL_EXTRA_BACKENDS
    ]
    for key in keys:
        ratio = entry.get(key)
        if (
            isinstance(ratio, (int, float))
            and not isinstance(ratio, bool)
            and math.isfinite(ratio)
            and ratio > 0
        ):
            out.append(float(ratio))
    return out


def _svg_log_x(ratio: float, x0: float, plot_w: float,
               lo: float = 0.0, hi: float = _MAX_LOG10) -> float:
    return x0 + (math.log10(ratio) - lo) / (hi - lo) * plot_w


def _svg_log_hi(old: dict, new: dict) -> float:
    """Axis top for the dumbbell chart: >= log10(2000), covering observed."""
    hi = _MAX_LOG10
    for store in (old, new):
        for entry in store.values():
            for ratio in _cell_warm_ratios(entry):
                hi = max(hi, math.log10(ratio))
    return hi


def _svg_log_lo(old: dict, new: dict) -> float:
    """Axis left bound for the dumbbell chart: below parity (1x).

    Defaults to ``log10(0.5)`` when the smallest observed positive ratio
    stays at or above ``0.55x``, otherwise ``log10(0.25)`` so the
    ``0.25x``/``0.50x`` ticks render with breathing room. When any
    observed positive ratio sits within ``0.05`` dex of the bound, the
    bound drops to the next lower half-dex
    (``floor((log10(min) - 0.05) * 2) / 2``) so every circle and value
    label stays right of the row titles.
    """
    min_ratio: float | None = None
    for store in (old, new):
        for entry in store.values():
            for ratio in _cell_warm_ratios(entry):
                if min_ratio is None or ratio < min_ratio:
                    min_ratio = ratio
    if min_ratio is None:
        return math.log10(0.5)
    lo = math.log10(0.5) if min_ratio >= 0.55 else math.log10(0.25)
    if math.log10(min_ratio) < lo + 0.05:
        lo = math.floor((math.log10(min_ratio) - 0.05) * 2) / 2
    return lo


# Conservative rotated X-label metrics (11px label font; macOS SF Pro
# upper bounds for the P2-1/P2-2 delta fix). Wide glyphs (W/M/@/%/&/#,
# round capitals O/Q/C/G/D, lowercase m/w) advance up to ~11px; every
# other ASCII glyph (digits, hyphen, remaining lowercase) fits in 8.0px.
# Non-ASCII codepoints (emoji via Apple Color Emoji fallback, CJK
# ideographs) advance up to ~16-21px at 11px, so they are charged
# 22.0px; the "…" ellipsis itself stays at the ASCII other-glyph bound.
# Full typographic box: 11px ascent above the baseline, 4px descent below.
_ROT_LABEL_ANGLE = -55.0
_ROT_LABEL_MAX_VISUAL = 210.0
_ROT_WIDE_CHARS = frozenset("WM@%mwOQCGD&#+")
_ROT_WIDE_ADVANCE = 11.5
_ROT_OTHER_ADVANCE = 8.0
_ROT_NON_ASCII_ADVANCE = 22.0
_ROT_ASCENT = 11.0
_ROT_DESCENT = 4.0
_ROT_PAD = 8.0
_ROT_COMMIT_BUDGET = 80.0


def _rot_advance(ch: str) -> float:
    """Conservative per-character advance upper bound at 11px."""
    if ch == "…":
        # The truncation ellipsis is narrow; keep it at the ASCII bound
        # even though ord("…") == 0x2026 > 127.
        return _ROT_OTHER_ADVANCE
    if ord(ch) > 127:
        return _ROT_NON_ASCII_ADVANCE
    return _ROT_WIDE_ADVANCE if ch in _ROT_WIDE_CHARS else _ROT_OTHER_ADVANCE


def _rot_visual_width(text: str) -> float:
    """Conservative visual width upper bound for a display string."""
    return sum(_rot_advance(c) for c in text)


def _rot_truncate(text: str, budget: float) -> str:
    """Truncate *text* to a conservative visual *budget*, appending …."""
    if _rot_visual_width(text) <= budget:
        return text
    out: list[str] = []
    acc = 0.0
    for ch in text:
        if acc + _rot_advance(ch) + _rot_advance("…") > budget:
            break
        out.append(ch)
        acc += _rot_advance(ch)
    return "".join(out) + "…"


def _trend_log_pos(ratio: float) -> float:
    """C1-smooth log-scale position with a 0x floor below parity.

    Exact ``log10`` for ``ratio >= 1.0`` (``f(1.0) = 0.0``,
    ``f'(1.0) = 1 / ln(10)``); a linear ramp ``(ratio - 1) / ln(10)``
    below parity so the axis bottom anchors at ``0x`` with a continuous
    value AND continuous first derivative at ``1.0x`` parity.
    """
    if ratio >= 1.0:
        return math.log10(ratio)
    return (ratio - 1.0) / math.log(10)


def _trend_line_fit(points: list[tuple[int, float]]) -> tuple[float, float]:
    """OLS log-linear fit over ``(index, log10(value))`` points.

    Returns ``(slope, intercept)`` with ``log10(v) ~= slope * i +
    intercept`` (``slope = 0.0`` when the index variance is zero).
    """
    indices = [float(i) for i, _ in points]
    log_vals = [math.log10(float(v)) for _, v in points]
    count = len(points)
    mean_i = sum(indices) / count
    mean_lv = sum(log_vals) / count
    denom = sum((i - mean_i) ** 2 for i in indices)
    if denom <= 0:
        return 0.0, mean_lv
    slope = (
        sum((i - mean_i) * (lv - mean_lv)
            for i, lv in zip(indices, log_vals)) / denom
    )
    return slope, mean_lv - slope * mean_i


def svg_trend(snapshots: list[dict], width: int = 880,
              height: int = 460) -> str:
    """Longitudinal geomean trend, log10 y-axis from a 0x floor.

    The y-axis bottom anchors at ``0x`` via a C1-smooth linear-to-log10
    ramp below parity ``1.0x`` (``_trend_log_pos``); every tick at or
    above ``1.0x`` keeps exact ``log10`` spacing. Parity ``1.00x`` gets
    a distinct dashed gridline, and each series with ``>= 2`` points
    gets a dashed OLS log-linear trendline.

    Each snapshot gets ONE rotated X label on a single baseline angling
    down-left (-55deg, end-anchored): the ultra-short ``wave-N`` display
    name (``baseline``, ``wave-5b``, ...) plus a smaller commit suffix,
    with the complete untruncated id and commit in a <title> child so
    both stay searchable/hoverable. Non-wave fallback ids (``"W"*64``,
    Unicode probes) render unchanged. At -55deg the perpendicular
    clearance between adjacent anchors is dx * sin(55°) ≈ 23.1px at n=25
    within width=880, well above the ~15px typographic box height, so all
    baselines stay disjoint through n=25 with no width scaling. Visible
    text is truncated to a conservative ≤210px visual width; left/bottom
    margins grow from the 180/160 baselines to cover the full (ascent,
    descent) bounding box of the longest visible label, keeping every
    rotated corner inside 0..width/height even for "W"*64.
    """
    has_mb = any(
        isinstance(s, dict) and snapshot_has_multibackend(s) for s in snapshots
    )
    warm = [
        (s.get("suite_summary") or {}).get("geomean_warm_ratio") for s in snapshots
    ]
    cold = [
        (s.get("suite_summary") or {}).get("geomean_cold_ratio") for s in snapshots
    ]
    mb_series: list[tuple[str, str, str, bool, list[float | None]]] = []
    if has_mb:
        for summary_key, backend, label, dashed in _MULTIBACKEND_TREND_SERIES:
            if summary_key in ("suite_warm", "suite_cold"):
                continue
            vals = [_multibackend_series_value(s, summary_key) for s in snapshots]
            if any(isinstance(v, float) for v in vals):
                mb_series.append((summary_key, backend, label, dashed, vals))
    nums = [v for v in warm + cold if isinstance(v, (int, float)) and v > 0]
    for _, _, _, _, vals in mb_series:
        nums.extend(v for v in vals if isinstance(v, float) and v > 0)
    nofib_series = _nofib_trend_series(snapshots)
    for _, _, _, _, _, vals in nofib_series:
        nums.extend(v for v in vals if isinstance(v, float) and v > 0)
    if not nums:
        return "<svg><text>No paired data</text></svg>"
    # Visible display strings: ultra-short wave labels, truncated to a
    # bounded visual width, while the <title> keeps the complete id and
    # commit verbatim (searchable/hoverable).
    displays: list[tuple[str, str, str, str]] = []
    shorts = snapshot_short_labels(snapshots)
    for snap, short in zip(snapshots, shorts):
        full_id = str(snap.get("id"))
        full_commit = str(snap.get("commit"))
        commit_disp = _rot_truncate(full_commit, _ROT_COMMIT_BUDGET)
        suffix = f" ({commit_disp})"
        id_disp = _rot_truncate(
            short, _ROT_LABEL_MAX_VISUAL - _rot_visual_width(suffix))
        displays.append((full_id, full_commit, id_disp, suffix))
    longest = max(
        [_rot_visual_width(id_disp + suffix) for _, _, id_disp, suffix in displays]
        + [0.0]
    )
    rad = math.radians(_ROT_LABEL_ANGLE)
    cos_a, sin_a = abs(math.cos(rad)), abs(math.sin(rad))
    margin = {
        "l": max(180, math.ceil(cos_a * longest + sin_a * _ROT_ASCENT + _ROT_PAD)),
        "r": 24,
        "t": 20,
        "b": max(160, math.ceil(
            10 + sin_a * longest + cos_a * _ROT_DESCENT + _ROT_PAD)),
    }
    plot_w = width - margin["l"] - margin["r"]
    plot_h = height - margin["t"] - margin["b"]
    # Bottom of the axis anchors at 0x via the C1-smooth ramp; every tick
    # at or above parity 1.0x keeps exact log10 spacing.
    lo = min(-1.0 / math.log(10), math.floor(math.log10(min(nums))))
    hi = max(1, math.ceil(math.log10(max(nums))))
    if hi <= lo:
        hi = lo + 1

    def y_of(ratio: float) -> float:
        frac = (_trend_log_pos(ratio) - lo) / (hi - lo)
        return margin["t"] + (1.0 - frac) * plot_h

    def x_of(i: int, n: int) -> float:
        if n == 1:
            return margin["l"] + plot_w / 2
        return margin["l"] + i / (n - 1) * plot_w

    parts = [
        f'<svg viewBox="0 0 {width} {height}" role="img" '
        'aria-label="Longitudinal geomean trend, log10 y-axis">'
    ]
    base_y = margin["t"] + plot_h
    # 0x floor label at the axis bottom.
    parts.append(
        f'<line x1="{margin["l"]}" y1="{base_y:.1f}" '
        f'x2="{width - margin["r"]}" y2="{base_y:.1f}" stroke="#e5e7eb"/>'
        f'<text x="{margin["l"] - 8}" y="{base_y + 4:.1f}" text-anchor="end" '
        'font-size="11" fill="#4b5563">0x</text>'
    )
    # Optional sub-parity tick.
    if lo < _trend_log_pos(0.5):
        y_half = y_of(0.5)
        parts.append(
            f'<line x1="{margin["l"]}" y1="{y_half:.1f}" '
            f'x2="{width - margin["r"]}" y2="{y_half:.1f}" stroke="#e5e7eb"/>'
            f'<text x="{margin["l"] - 8}" y="{y_half + 4:.1f}" '
            'text-anchor="end" font-size="11" fill="#4b5563">0.50x</text>'
        )
    # Parity 1.00x with a distinct subtle dashed gridline.
    y_parity = y_of(1.0)
    parts.append(
        f'<line x1="{margin["l"]}" y1="{y_parity:.1f}" '
        f'x2="{width - margin["r"]}" y2="{y_parity:.1f}" stroke="#9ca3af" '
        'stroke-dasharray="3,3"/>'
        f'<text x="{margin["l"] - 8}" y="{y_parity + 4:.1f}" text-anchor="end" '
        f'font-size="11" fill="#4b5563">{fmt_ratio(1.0)}</text>'
    )
    for tick in LOG_TICKS_HTML:
        if tick < 1.0 or tick > 10 ** hi:
            continue
        if tick == 1.0:
            continue
        y = y_of(tick)
        parts.append(
            f'<line x1="{margin["l"]}" y1="{y:.1f}" x2="{width - margin["r"]}" '
            f'y2="{y:.1f}" stroke="#e5e7eb"/>'
            f'<text x="{margin["l"] - 8}" y="{y + 4:.1f}" text-anchor="end" '
            f'font-size="11" fill="#4b5563">{fmt_ratio(tick)}</text>'
        )
    n = len(snapshots)
    parts.append(
        f'<text x="{margin["l"]}" y="13" font-size="11" fill="#6b7280" '
        f'class="coverage-note">{xml_escape(_COVERAGE_LEGEND_NOTE)}</text>'
    )
    for series, color, name, summary_key in (
        (warm, "#0f766e", "Temurin 25 warm", "suite_warm"),
        (cold, "#6b7280", "Temurin 25 cold", "suite_cold"),
    ):
        indexed = [
            (i, v)
            for i, v in enumerate(series)
            if isinstance(v, (int, float)) and v > 0
        ]
        if not indexed:
            continue
        if has_mb:
            parts.append(
                f'<g data-backend="{summary_key}" data-family="jvm">'
            )
        coverages = {
            i: _parse_cells_coverage(
                _multibackend_series_cells(snapshots[i], summary_key))
            for i, _ in indexed
        }
        pts = [(x_of(i, n), y_of(v)) for i, v in indexed]
        # Connecting segments: solid only when BOTH endpoints are
        # full-coverage, dashed (5 3) whenever either is partial.
        for ((x1, y1), (i, _v1)), ((x2, y2), (j, _v2)) in zip(
                zip(pts, indexed), zip(pts[1:], indexed[1:])):
            if j != i + 1:
                continue
            seg = _coverage_segment_attrs(color, coverages[i], coverages[j])
            parts.append(
                f'<line x1="{x1:.1f}" y1="{y1:.1f}" '
                f'x2="{x2:.1f}" y2="{y2:.1f}" fill="none" {seg}/>'
            )
        if len(pts) >= 2:
            slope, intercept = _trend_line_fit(indexed)
            i_first = indexed[0][0]
            i_last = indexed[-1][0]
            fit_first = 10 ** (intercept + slope * i_first)
            fit_last = 10 ** (intercept + slope * i_last)
            per_wave_pct = (10 ** slope - 1.0) * 100.0
            parts.append(
                f'<line class="trendline" '
                f'x1="{x_of(i_first, n):.1f}" '
                f'y1="{y_of(max(0.0, fit_first)):.1f}" '
                f'x2="{x_of(i_last, n):.1f}" '
                f'y2="{y_of(max(0.0, fit_last)):.1f}" '
                f'stroke="{color}" stroke-width="1.6" stroke-dasharray="6,4" '
                f'opacity="0.72">'
                f"<title>{xml_escape(name)} trendline: "
                f"{fmt_ratio(fit_first)} -&gt; {fmt_ratio(fit_last)} "
                f"({per_wave_pct:+.1f}%/wave)</title></line>"
            )
        ratio_key = ("warm_ratio" if summary_key == "suite_warm"
                       else "cold_ratio")
        for (x, y), (i, v) in zip(pts, indexed):
            cells_txt = _multibackend_series_cells(snapshots[i], summary_key)
            bench_suffix = (
                f" ({xml_escape(cells_txt)}"
                f"{_cells_tooltip_noun(cells_txt)})"
                if cells_txt != "n/a"
                else ""
            )
            marker = _coverage_marker_attrs(color, coverages[i])
            warn = xml_escape(
                _partial_coverage_warning(coverages[i]))
            common_suffix = ""
            if i > 0:
                prev_cells = (snapshots[i - 1].get("cells")
                              if isinstance(snapshots[i - 1], dict) else None)
                cur_cells = (snapshots[i].get("cells")
                             if isinstance(snapshots[i], dict) else None)
                common_suffix = _common_subset_tooltip_suffix(
                    prev_cells, cur_cells, ratio_key)
            parts.append(
                f'<circle cx="{x:.1f}" cy="{y:.1f}" r="4" {marker}>'
                f"<title>{xml_escape(name)}: {fmt_ratio(v)}"
                f"{bench_suffix}{warn}{common_suffix}</title></circle>"
            )
        if has_mb:
            parts.append("</g>")
    for summary_key, backend, label, _dashed, values in mb_series:
        color = BACKENDS[backend]["color"]
        family = BACKENDS[backend]["family"]
        indexed = [(i, v) for i, v in enumerate(values) if isinstance(v, float)]
        coverages = {
            i: _parse_cells_coverage(
                _multibackend_series_cells(snapshots[i], summary_key))
            for i, _ in indexed
        }
        runs: list[list[tuple[int, float]]] = []
        for i, v in indexed:
            if runs and i == runs[-1][-1][0] + 1:
                runs[-1].append((i, v))
            else:
                runs.append([(i, v)])
        parts.append(
            f'<g data-backend="{xml_escape(summary_key)}" '
            f'data-family="{xml_escape(family)}">'
        )
        for run in runs:
            for (i, v), (j, w) in zip(run, run[1:]):
                seg = _coverage_segment_attrs(
                    color, coverages[i], coverages[j])
                parts.append(
                    f'<line x1="{x_of(i, n):.1f}" y1="{y_of(v):.1f}" '
                    f'x2="{x_of(j, n):.1f}" y2="{y_of(w):.1f}" '
                    f'fill="none" {seg}/>'
                )
        if len(indexed) >= 2:
            slope, intercept = _trend_line_fit(indexed)
            i_first = indexed[0][0]
            i_last = indexed[-1][0]
            if i_last > i_first:
                fit_first = 10 ** (intercept + slope * i_first)
                fit_last = 10 ** (intercept + slope * i_last)
                per_wave_pct = (10 ** slope - 1.0) * 100.0
                parts.append(
                    f'<line class="trendline" '
                    f'x1="{x_of(i_first, n):.1f}" '
                    f'y1="{y_of(max(0.0, fit_first)):.1f}" '
                    f'x2="{x_of(i_last, n):.1f}" '
                    f'y2="{y_of(max(0.0, fit_last)):.1f}" '
                    f'stroke="{color}" stroke-width="1.4" stroke-dasharray="4,4" '
                    f'opacity="0.65">'
                    f"<title>{xml_escape(label)} trendline: "
                    f"{fmt_ratio(fit_first)} -&gt; {fmt_ratio(fit_last)} "
                    f"({per_wave_pct:+.1f}%/wave)</title></line>"
                )
        for i, v in indexed:
            cells_txt = _multibackend_series_cells(snapshots[i], summary_key)
            marker = _coverage_marker_attrs(color, coverages[i])
            warn = xml_escape(
                _partial_coverage_warning(coverages[i]))
            parts.append(
                f'<circle cx="{x_of(i, n):.1f}" cy="{y_of(v):.1f}" r="4" '
                f'{marker}>'
                f"<title>{xml_escape(label)}: {fmt_ratio(v)} "
                f"({xml_escape(cells_txt)}"
                f"{_cells_tooltip_noun(cells_txt)}){warn}</title></circle>"
            )
        parts.append("</g>")
    for slot, family, label, speed, _dashed, values in nofib_series:
        color = _STRAT_SPEED_COLORS[speed]
        indexed = [(i, v) for i, v in enumerate(values) if isinstance(v, float)]
        coverages = {
            i: _nofib_summary_coverage(snapshots[i].get(slot))
            if isinstance(snapshots[i], dict) else None
            for i, _ in indexed
        }
        runs: list[list[tuple[int, float]]] = []
        for i, v in indexed:
            if runs and i == runs[-1][-1][0] + 1:
                runs[-1].append((i, v))
            else:
                runs.append([(i, v)])
        parts.append(
            f'<g data-backend="{xml_escape(slot)}" '
            f'data-family="{xml_escape(family)}">'
        )
        for run in runs:
            for (i, v), (j, w) in zip(run, run[1:]):
                seg = _coverage_segment_attrs(
                    color, coverages[i], coverages[j], width=1.6)
                parts.append(
                    f'<line x1="{x_of(i, n):.1f}" y1="{y_of(v):.1f}" '
                    f'x2="{x_of(j, n):.1f}" y2="{y_of(w):.1f}" '
                    f'fill="none" {seg}/>'
                )
        for i, v in indexed:
            marker = _coverage_marker_attrs(color, coverages[i])
            warn = xml_escape(
                _partial_coverage_warning(coverages[i]))
            parts.append(
                f'<circle cx="{x_of(i, n):.1f}" cy="{y_of(v):.1f}" r="3" '
                f'{marker}>'
                f"<title>{xml_escape(label)}: {fmt_ratio(v)}{warn}"
                f"</title></circle>"
            )
        parts.append("</g>")
    y_lab = base_y + 10
    parts.append(
        f'<line x1="{margin["l"]}" y1="{base_y:.1f}" '
        f'x2="{width - margin["r"]}" y2="{base_y:.1f}" stroke="#9ca3af"/>'
    )
    # P2-1: exactly ONE rotated baseline per snapshot. The stacked second
    # line (y_commit = y_id + 18) sat 18px below the id baseline, cutting
    # the perpendicular clearance to snapshot i+1 to ~4px at n=25.
    for i, (full_id, full_commit, id_disp, suffix) in enumerate(displays):
        x = x_of(i, n)
        parts.append(
            f'<line x1="{x:.1f}" y1="{base_y:.1f}" x2="{x:.1f}" '
            f'y2="{base_y + 5:.1f}" stroke="#9ca3af"/>'
            f'<text transform="rotate({_ROT_LABEL_ANGLE:g}, {x:.1f}, {y_lab:.1f})" '
            f'x="{x:.1f}" y="{y_lab:.1f}" text-anchor="end" '
            f'font-size="11" fill="#1f2937">{xml_escape(id_disp)}'
            f'<tspan fill="#6b7280" font-size="10">{xml_escape(suffix)}</tspan>'
            f"<title>{xml_escape(full_id)} @ {xml_escape(full_commit)}</title></text>"
        )
    parts.append("</svg>")
    return "".join(parts)


def _dumbbell_order(old: dict, new: dict) -> list[str]:
    """Cell ids by descending max ratio, tie-broken by id (deterministic)."""
    def key(cell_id: str) -> tuple[float, str]:
        ratio = (
            new.get(cell_id, {}).get("warm_ratio")
            or old.get(cell_id, {}).get("warm_ratio")
            or 0.0
        )
        try:
            order = -float(ratio)
        except (TypeError, ValueError):
            order = 0.0
        return (order, cell_id)

    return sorted(set(old) | set(new), key=key)


def svg_dumbbell(old: dict, new: dict, old_label: str, new_label: str,
                 width: int = 880, row_h: int = 30,
                 carried: dict | None = None) -> str:
    """Per-cell ○ vs ● comparison on a horizontal log axis (1x..2000x+).

    Hover tooltips lead with ultra-short ``wave-N`` names while keeping
    the full snapshot ids verbatim for searchability. ``carried`` maps
    backend ids to :func:`carried_backend_sources` metadata; carried
    markers name their source snapshot id and coverage (``LLVM BC ·
    14/39 (carried from <snap_id>)``) instead of claiming to be
    latest-snapshot measurements.
    """
    old_short = short_wave_label(str(old_label))
    new_short = short_wave_label(str(new_label))
    cell_ids = _dumbbell_order(old, new)
    if not cell_ids:
        return "<svg><text>No paired data</text></svg>"
    hi = _svg_log_hi(old, new)
    lo = _svg_log_lo(old, new)
    def _extra_backend_visible(entry: object, backend: str,
                               rkey: str) -> bool:
        """True when a Section 2 cell shows *backend* paired or gapped."""
        if not isinstance(entry, dict):
            return False
        ratio = entry.get(f"{backend}_warm_ratio")
        if (isinstance(ratio, (int, float))
                and not isinstance(ratio, bool)
                and math.isfinite(ratio)
                and ratio > 0):
            return True
        void = entry.get(rkey)
        if (isinstance(void, (int, float))
                and not isinstance(void, bool)
                and math.isfinite(void)
                and void > 0):
            return True
        return backend_why_not(entry, backend) is not None

    has_mb = any(
        isinstance(entry, dict)
        and any(
            _extra_backend_visible(
                entry, backend, f"{backend}_warm_ratio")
            for backend, _ in _DUMBBELL_EXTRA_BACKENDS
        )
        for entry in new.values()
    )
    active_cov_cols = _dumbbell_coverage_cols(new)
    cov_col_w = 18
    cov_extra_w = (len(active_cov_cols) * cov_col_w + 14) if active_cov_cols else 0
    label_x = 242
    margin = {
        "l": 250 + cov_extra_w,
        "r": 90,
        "t": 58,
        "b": 38,
    }
    eff_width = width + cov_extra_w
    plot_w = eff_width - margin["l"] - margin["r"]
    height = margin["t"] + margin["b"] + row_h * len(cell_ids)
    parts = [
        f'<svg viewBox="0 0 {eff_width} {height}" role="img" '
        'aria-label="Per-cell warm ratio dumbbell chart, log axis">'
    ]
    if active_cov_cols:
        for col_idx, (backend, short_code, rkey) in enumerate(active_cov_cols):
            b_info = BACKENDS[backend]
            col_cx = label_x + 14 + col_idx * cov_col_w
            resolved_ids = {
                cid
                for cid in cell_ids
                if isinstance((new.get(cid) or {}).get(rkey), (int, float))
                and not isinstance((new.get(cid) or {}).get(rkey), bool)
                and math.isfinite((new.get(cid) or {}).get(rkey))
                and (new.get(cid) or {}).get(rkey) > 0
            }
            resolved_n = len(resolved_ids)
            gap_n = sum(
                1
                for cid in cell_ids
                if cid not in resolved_ids
                and backend_why_not(new.get(cid) or {}, backend)
                is not None
            )
            gap_suffix = (f", {gap_n} gap{'s' if gap_n != 1 else ''}"
                          if gap_n else "")
            carry_info = (carried or {}).get(backend)
            if carry_info is not None:
                short_label = _CARRYFORWARD_SHORT_LABELS.get(
                    backend, b_info["label"])
                header_title = (
                    f"{short_label} warm coverage "
                    f"({carry_info['resolved']} resolved warm cells, "
                    f"carried from {carry_info['snap_id']}{gap_suffix}; "
                    f"see Coverage accounting for the warm-eligible N/M)"
                )
            else:
                cold_n = sum(
                    1 for cid in cell_ids if cid in COLD_ONLY_CELL_IDS)
                header_title = (
                    f"{b_info['label']} warm coverage "
                    f"({resolved_n}/{len(cell_ids) - cold_n} "
                    f"warm-eligible cells{gap_suffix})"
                )
            parts.append(
                f'<g data-backend="{backend}" data-family="{b_info["family"]}">'
                f'<text x="{col_cx:.1f}" y="{margin["t"] - 10:.1f}" '
                f'text-anchor="middle" font-size="10" font-weight="700" '
                f'fill="{b_info["color"]}">'
                f"<title>{xml_escape(header_title)}</title>"
                f"{xml_escape(short_code)}</text></g>"
            )
        sep_x = margin["l"] - 6
        parts.append(
            f'<line x1="{sep_x:.1f}" y1="{margin["t"] - 20}" x2="{sep_x:.1f}" '
            f'y2="{height - margin["b"] + 10}" stroke="#d1d5db"/>'
        )
    tick_label_y = margin["t"] - 10
    for tick in LOG_TICKS_DUMBELL:
        if not (10 ** lo - 1e-9 <= tick <= 10 ** hi + 1e-9):
            continue
        x = _svg_log_x(tick, margin["l"], plot_w, lo=lo, hi=hi)
        if tick == 1.0:
            parts.append(
                f'<line x1="{x:.1f}" y1="{margin["t"] - 6}" x2="{x:.1f}" '
                f'y2="{height - margin["b"] + 10}" stroke="#9ca3af" '
                f'stroke-dasharray="3,3"/>'
                f'<text x="{x:.1f}" y="{tick_label_y:.1f}" '
                f'transform="rotate(-45 {x:.1f} {tick_label_y:.1f})" '
                f'text-anchor="start" font-weight="600" '
                f'font-size="11" fill="#1f2937">{fmt_ratio(tick)}</text>'
            )
        else:
            parts.append(
                f'<line x1="{x:.1f}" y1="{margin["t"] - 6}" x2="{x:.1f}" '
                f'y2="{height - margin["b"] + 10}" stroke="#e5e7eb"/>'
                f'<text x="{x:.1f}" y="{tick_label_y:.1f}" '
                f'transform="rotate(-45 {x:.1f} {tick_label_y:.1f})" '
                f'text-anchor="start" '
                f'font-size="11" fill="#4b5563">{fmt_ratio(tick)}</text>'
            )
    parts.append(
        f'<text x="{margin["l"]}" y="{height - 8}" font-size="11" '
        f'fill="#4b5563">&lt;1x faster than native (left) \u00b7 1x parity '
        f"(dashed) \u2192 slower on target (right), log scale</text>"
    )
    for i, cell_id in enumerate(cell_ids):
        y = margin["t"] + i * row_h + 10.0
        new_entry = new.get(cell_id, {}) or {}
        old_ratio = (old.get(cell_id, {}) or {}).get("warm_ratio")
        new_ratio = new_entry.get("warm_ratio")
        old_ratio = (
            float(old_ratio)
            if isinstance(old_ratio, (int, float)) and old_ratio > 0
            else None
        )
        new_ratio = (
            float(new_ratio)
            if isinstance(new_ratio, (int, float)) and new_ratio > 0
            else None
        )
        label = cell_id if len(cell_id) <= 34 else cell_id[:33] + "…"
        parts.append(
            f'<text x="{label_x}" y="{y + 4:.1f}" text-anchor="end" '
            f'font-size="11" fill="#1f2937">{xml_escape(label)}</text>'
        )
        if active_cov_cols:
            for col_idx, (backend, _, rkey) in enumerate(active_cov_cols):
                b_info = BACKENDS[backend]
                col_cx = label_x + 14 + col_idx * cov_col_w
                rval = new_entry.get(rkey)
                present = (
                    isinstance(rval, (int, float))
                    and not isinstance(rval, bool)
                    and math.isfinite(rval)
                    and rval > 0
                )
                if present:
                    parts.append(
                        f'<g data-backend="{backend}" '
                        f'data-family="{b_info["family"]}">'
                        f'<text x="{col_cx:.1f}" y="{y + 4:.1f}" '
                        f'text-anchor="middle" font-size="11" '
                        f'font-weight="700" fill="{b_info["color"]}">'
                        f"<title>{xml_escape(b_info['label'])} \u00b7 "
                        f"{xml_escape(cell_id)}: "
                        f"{fmt_ratio(float(rval))}</title>"
                        f"\u25CF</text></g>"
                    )
                elif backend_why_not(new_entry, backend) is not None:
                    parts.append(
                        f'<g data-backend="{backend}" '
                        f'data-family="{b_info["family"]}">'
                        f'<circle class="dot-hollow" '
                        f'cx="{col_cx:.1f}" cy="{y:.1f}" r="4.2" '
                        f'fill="var(--bg-surface)" '
                        f'stroke="{b_info["color"]}" stroke-width="1.8">'
                        f"<title>{_coverage_dot_title(new_entry, backend, cell_id)}"
                        f"</title></circle></g>"
                    )
                else:
                    parts.append(
                        f'<g data-backend="{backend}" '
                        f'data-family="{b_info["family"]}">'
                        f'<text class="dot-unrun" x="{col_cx:.1f}" y="{y + 4:.1f}" '
                        f'text-anchor="middle" font-size="11" fill="#d1d5db">'
                        f"<title>{xml_escape(b_info['label'])} \u00b7 "
                        f"{xml_escape(cell_id)}: "
                        f"not yet run on this snapshot</title>"
                        f"\u00b7</text></g>"
                    )
        if has_mb:
            parts.append('<g data-backend="temurin" data-family="jvm">')
        color = "#6b7280"
        if old_ratio and new_ratio:
            ratio_gain = old_ratio / new_ratio
            if ratio_gain > 1.05:
                color = "#0f766e"
            elif ratio_gain < 0.95:
                color = "#b91c1c"
            x1 = _svg_log_x(old_ratio, margin["l"], plot_w, lo=lo, hi=hi)
            x2 = _svg_log_x(new_ratio, margin["l"], plot_w, lo=lo, hi=hi)
            parts.append(
                f'<line x1="{x1:.1f}" y1="{y:.1f}" x2="{x2:.1f}" y2="{y:.1f}" '
                f'stroke="{color}" stroke-width="2" opacity="0.6"/>'
            )
            tip = f"ratio gain {ratio_gain:.2f}x"
        else:
            tip = "unpaired in one snapshot"
        if old_ratio:
            x = _svg_log_x(old_ratio, margin["l"], plot_w, lo=lo, hi=hi)
            parts.append(
                f'<circle cx="{x:.1f}" cy="{y:.1f}" r="4.5" fill="#ffffff" '
                f'stroke="#6b7280" stroke-width="2">'
                f"<title>{xml_escape(old_short)} ({xml_escape(str(old_label))}): "
                f"{fmt_ratio(old_ratio)}</title></circle>"
            )
        if new_ratio:
            x = _svg_log_x(new_ratio, margin["l"], plot_w, lo=lo, hi=hi)
            parts.append(
                f'<circle cx="{x:.1f}" cy="{y:.1f}" r="4.5" fill="{color}" '
                f'stroke="{color}">'
                f"<title>{xml_escape(new_short)} ({xml_escape(str(new_label))}): "
                f"{fmt_ratio(new_ratio)} "
                f"({xml_escape(tip)})</title></circle>"
            )
            parts.append(
                f'<text x="{x:.1f}" y="{y + 15.5:.1f}" text-anchor="middle" '
                f'font-size="10" fill="{color}">{fmt_ratio(new_ratio)}</text>'
            )
        if has_mb:
            parts.append("</g>")
            for backend, dy in _DUMBBELL_EXTRA_BACKENDS:
                b_ratio = new_entry.get(f"{backend}_warm_ratio")
                if not (
                    isinstance(b_ratio, (int, float))
                    and not isinstance(b_ratio, bool)
                    and math.isfinite(b_ratio)
                    and b_ratio > 0
                ):
                    continue
                b_info = BACKENDS[backend]
                bx = _svg_log_x(
                    float(b_ratio), margin["l"], plot_w, lo=lo, hi=hi
                )
                by = y + dy
                b_ms = new_entry.get(f"{backend}_warm_ms")
                b_nat = new_entry.get(f"{backend}_warm_native_ms")
                ms_detail = ""
                if (
                    isinstance(b_ms, (int, float))
                    and not isinstance(b_ms, bool)
                    and math.isfinite(b_ms)
                    and b_ms > 0
                    and isinstance(b_nat, (int, float))
                    and not isinstance(b_nat, bool)
                    and math.isfinite(b_nat)
                    and b_nat > 0
                ):
                    ms_detail = (
                        f" ({float(b_ms):.3g} ms vs {float(b_nat):.3g} ms native)"
                    )
                carry_marker = (carried or {}).get(backend)
                if carry_marker is not None:
                    short_label = _CARRYFORWARD_SHORT_LABELS.get(
                        backend, b_info["label"])
                    marker_title = (
                        f"{short_label} \u00b7 "
                        f"{carry_marker['resolved']}/"
                        f"{carry_marker['total']} "
                        f"(carried from {carry_marker['snap_id']}) "
                        f"\u00b7 {cell_id}: "
                        f"{fmt_ratio(float(b_ratio))}{ms_detail}"
                    )
                else:
                    marker_title = (
                        f"{b_info['label']} warm @ "
                        f"{new_short} ({new_label}) "
                        f"\u00b7 {cell_id}: "
                        f"{fmt_ratio(float(b_ratio))}{ms_detail}"
                    )
                parts.append(
                    f'<g data-backend="{backend}" '
                    f'data-family="{b_info["family"]}">'
                    f'<circle cx="{bx:.1f}" cy="{by:.1f}" r="3.8" '
                    f'fill="{b_info["color"]}" stroke="#ffffff" '
                    f'stroke-width="1" opacity="0.92">'
                    f"<title>{xml_escape(marker_title)}"
                    f"</title></circle></g>"
                )
    parts.append("</svg>")
    return "".join(parts)


def svg_nofib(nofib: dict, width: int = 880) -> str:
    """Strip plot of per-benchmark ratios grouped by nofib category."""
    benchmarks = nofib.get("benchmarks") or {}
    if not benchmarks:
        return "<p class='legend'>No per-benchmark nofib data.</p>"
    by_cat: dict[str, list[tuple[str, float]]] = {}
    for name, info in benchmarks.items():
        ratio = info.get("ratio")
        if isinstance(ratio, (int, float)) and math.isfinite(ratio) and ratio > 0:
            by_cat.setdefault(str(info.get("category", "unknown")), []).append(
                (str(name), float(ratio))
            )
    if not by_cat:
        return "<p class='legend'>No per-benchmark nofib data.</p>"
    cats = sorted(by_cat)
    margin = {"l": 110, "r": 60, "t": 30, "b": 30}
    plot_w = width - margin["l"] - margin["r"]
    row_h, top_pad = 64, 10
    height = margin["t"] + margin["b"] + row_h * len(cats)
    all_ratios = [r for vals in by_cat.values() for _, r in vals]
    lo = math.floor(math.log10(min(all_ratios)))
    hi = math.ceil(math.log10(max(all_ratios)))
    if hi <= lo:
        hi = lo + 1
    parts = [
        f'<svg viewBox="0 0 {width} {height}" role="img" '
        'aria-label="nofib per-benchmark ratio distribution, log axis">'
    ]
    for tick in LOG_TICKS_HTML:
        if not (10 ** lo <= tick <= 10 ** hi):
            continue
        x = margin["l"] + (math.log10(tick) - lo) / (hi - lo) * plot_w
        parts.append(
            f'<line x1="{x:.1f}" y1="{margin["t"] - 6}" x2="{x:.1f}" '
            f'y2="{height - margin["b"] + 6}" stroke="#e5e7eb"/>'
            f'<text x="{x:.1f}" y="{margin["t"] - 12}" text-anchor="middle" '
            f'font-size="11" fill="#4b5563">{fmt_ratio(tick)}</text>'
        )
    geo_by_cat = nofib.get("category_geomeans") or {}
    for i, cat in enumerate(cats):
        y = margin["t"] + i * row_h + row_h / 2
        parts.append(
            f'<text x="{margin["l"] - 8}" y="{y + 4:.1f}" text-anchor="end" '
            f'font-size="12" fill="#1f2937">{xml_escape(cat)}</text>'
        )
        for name, ratio in sorted(by_cat[cat], key=lambda t: (t[1], t[0])):
            x = margin["l"] + (math.log10(ratio) - lo) / (hi - lo) * plot_w
            digest = int(hashlib.sha256(name.encode()).hexdigest()[:8], 16)
            jy = y - 14 + (digest % 29)
            parts.append(
                f'<circle cx="{x:.1f}" cy="{jy}" r="3.5" fill="#0f766e" '
                f'opacity="0.65">'
                f"<title>{xml_escape(name)}: {fmt_ratio(ratio)}</title></circle>"
            )
        geo = geo_by_cat.get(cat)
        if isinstance(geo, (int, float)) and geo > 0:
            x = margin["l"] + (math.log10(geo) - lo) / (hi - lo) * plot_w
            parts.append(
                f'<line x1="{x:.1f}" y1="{y - 20}" x2="{x:.1f}" y2="{y + 20}" '
                f'stroke="#111827" stroke-width="2.5">'
                f"<title>{xml_escape(cat)} geomean: {fmt_ratio(geo)}</title></line>"
            )
    parts.append("</svg>")
    return "".join(parts)


# --------------------------------------------------------------------------
# Inline code/math formatting for the Optimizations column
# --------------------------------------------------------------------------

_CODE_SPAN_RE = re.compile(r"`([^`]+)`")
_MATH_SPAN_RE = re.compile(r"\$([^$]+)\$")

_LATEX_REPLACEMENTS: list[tuple[str, str]] = [
    ("\\leq", "\u2264"),
    ("\\geq", "\u2265"),
    ("\\cdot", "\u00b7"),
    ("\\times", "\u00d7"),
    ("\\le", "\u2264"),
    ("\\ge", "\u2265"),
    ("\\approx", "\u2248"),
    ("\\pm", "\u00b1"),
    ("\\Delta", "\u0394"),
    ("\\mu", "\u00b5"),
]

_SUPERSCRIPT_MAP: dict[str, str] = {
    "0": "\u2070",
    "1": "\u00b9",
    "2": "\u00b2",
    "3": "\u00b3",
    "4": "\u2074",
    "5": "\u2075",
    "6": "\u2076",
    "7": "\u2077",
    "8": "\u2078",
    "9": "\u2079",
    "+": "\u207a",
    "-": "\u207b",
    "=": "\u207c",
    "(": "\u207d",
    ")": "\u207e",
    "n": "\u207f",
    "k": "\u1d4f",
}


def _apply_latex_replacements(text: str) -> str:
    for old, new in _LATEX_REPLACEMENTS:
        text = text.replace(old, new)
    return text


def _find_matching_brace(text: str, open_idx: int) -> int:
    """Index of the `}` matching `text[open_idx] == '{'`, or -1."""
    depth = 0
    for j in range(open_idx, len(text)):
        if text[j] == "{":
            depth += 1
        elif text[j] == "}":
            depth -= 1
            if depth == 0:
                return j
    return -1


def _render_math_html(inner: str) -> str:
    out: list[str] = []
    buf: list[str] = []

    def flush() -> None:
        if buf:
            out.append(xml_escape("".join(buf)))
            buf.clear()

    i = 0
    while i < len(inner):
        ch = inner[i]
        if ch == "^":
            if i + 1 < len(inner) and inner[i + 1] == "{":
                end = _find_matching_brace(inner, i + 1)
                if end != -1:
                    flush()
                    out.append(f"<sup>{_render_math_html(inner[i + 2:end])}</sup>")
                    i = end + 1
                    continue
                flush()
                i += 2
                continue
            if i + 1 < len(inner):
                flush()
                out.append(f"<sup>{xml_escape(inner[i + 1])}</sup>")
                i += 2
                continue
            i += 1
            continue
        if ch == "_":
            if i + 1 < len(inner) and inner[i + 1] == "{":
                end = _find_matching_brace(inner, i + 1)
                if end != -1:
                    flush()
                    out.append(f"<sub>{_render_math_html(inner[i + 2:end])}</sub>")
                    i = end + 1
                    continue
                flush()
                i += 2
                continue
            if i + 1 < len(inner):
                flush()
                out.append(f"<sub>{xml_escape(inner[i + 1])}</sub>")
                i += 2
                continue
            i += 1
            continue
        if ch in ("`", "$"):
            i += 1
            continue
        if ch in ("{", "}"):
            # Lone braces outside ^/_{} delimiters carry no meaning; drop.
            i += 1
            continue
        buf.append(ch)
        i += 1
    flush()
    html = "".join(out)
    stripped = html.lstrip()
    if stripped.startswith("O("):
        idx = html.find("O(")
        html = html[:idx] + "<i>O</i>(" + html[idx + 2:]
    return html


def _format_math_html(content: str) -> str:
    return _render_math_html(_apply_latex_replacements(content))


def _format_plain_html(segment: str) -> str:
    parts = _MATH_SPAN_RE.split(segment)
    out: list[str] = []
    for idx, piece in enumerate(parts):
        if idx % 2 == 1:
            out.append(_format_math_html(piece))
        else:
            cleaned = piece.replace("`", "").replace("$", "")
            out.append(xml_escape(cleaned))
    return "".join(out)


def format_inline_html(text: str) -> str:
    """Render an optimization summary as safe inline HTML.

    Single-backtick code spans become ``<code>`` (``$`` inside code is
    literal); ``$...$`` math becomes ``<i>O</i>`` / ``<sup>`` / ``<sub>``
    with LaTeX operators mapped to Unicode. No raw backticks or
    ``$...$`` wrappers leak through.
    """
    text = text.replace("``", "")
    parts = _CODE_SPAN_RE.split(text)
    out: list[str] = []
    for idx, piece in enumerate(parts):
        if idx % 2 == 1:
            out.append(f"<code>{xml_escape(piece)}</code>")
        else:
            out.append(_format_plain_html(piece))
    return "".join(out)


def _render_math_markdown(inner: str) -> str:
    out: list[str] = []
    i = 0
    while i < len(inner):
        ch = inner[i]
        if ch == "^":
            if i + 1 < len(inner) and inner[i + 1] == "{":
                end = _find_matching_brace(inner, i + 1)
                if end != -1:
                    sub = _render_math_markdown(inner[i + 2:end])
                    if sub and all(c in _SUPERSCRIPT_MAP for c in sub):
                        out.append("".join(_SUPERSCRIPT_MAP[c] for c in sub))
                    else:
                        out.append(f"^({sub})")
                    i = end + 1
                    continue
                i += 2
                continue
            if i + 1 < len(inner):
                nxt = inner[i + 1]
                if nxt in _SUPERSCRIPT_MAP:
                    out.append(_SUPERSCRIPT_MAP[nxt])
                else:
                    out.append(f"^{nxt}")
                i += 2
                continue
            i += 1
            continue
        if ch == "_":
            if i + 1 < len(inner) and inner[i + 1] == "{":
                end = _find_matching_brace(inner, i + 1)
                if end != -1:
                    sub = _render_math_markdown(inner[i + 2:end])
                    if len(sub) == 1:
                        out.append(f"_{sub}")
                    else:
                        out.append(f"_({sub})")
                    i = end + 1
                    continue
                i += 2
                continue
            if i + 1 < len(inner):
                out.append(f"_{inner[i + 1]}")
                i += 2
                continue
            i += 1
            continue
        if ch in ("`", "$"):
            i += 1
            continue
        if ch in ("{", "}"):
            i += 1
            continue
        out.append(ch)
        i += 1
    return "".join(out)


def _format_math_markdown(content: str) -> str:
    return _render_math_markdown(_apply_latex_replacements(content))


def _format_plain_markdown(segment: str) -> str:
    parts = _MATH_SPAN_RE.split(segment)
    out: list[str] = []
    for idx, piece in enumerate(parts):
        if idx % 2 == 1:
            out.append(_format_math_markdown(piece))
        else:
            out.append(piece.replace("`", "").replace("$", ""))
    return "".join(out)


def format_inline_markdown(text: str) -> str:
    """Render an optimization summary as plain Markdown text.

    Code spans are preserved verbatim; ``$...$`` math becomes plain /
    Unicode text (``$O(1)$`` -> ``O(1)``, ``$10^{19}$`` -> ``10¹⁹``) so
    no ``$`` math delimiters remain.
    """
    text = text.replace("``", "")
    parts = _CODE_SPAN_RE.split(text)
    out: list[str] = []
    for idx, piece in enumerate(parts):
        if idx % 2 == 1:
            out.append(f"`{piece}`")
        else:
            out.append(_format_plain_markdown(piece))
    return "".join(out)


def per_wave_rows(snapshots: list[dict]) -> list[dict]:
    """One row per ingested snapshot: short label + geomeans + summary.

    The curated summary comes from :data:`WAVE_OPTIMIZATIONS` via the
    disambiguated short label's base (``wave-5b`` -> ``wave-5``) and
    falls back to ``snap["label"]`` for unknown future waves.
    """
    shorts = snapshot_short_labels(snapshots)
    rows: list[dict] = []
    for idx, (snap, short) in enumerate(zip(snapshots, shorts)):
        summary = snap.get("suite_summary") or {}
        nofib = snap.get("nofib_summary") or {}
        norm_value, norm_source, norm_current = nofib_speed_slot_value(
            snapshots, idx, "nofib_norm_summary")
        slow_value, slow_source, slow_current = nofib_speed_slot_value(
            snapshots, idx, "nofib_slow_summary")
        rows.append({
            "wave": short,
            "id": str(snap.get("id", "")),
            "commit": str(snap.get("commit", "")),
            "warm_geomean": summary.get("geomean_warm_ratio"),
            "cold_geomean": summary.get("geomean_cold_ratio"),
            "nofib_geomean": nofib.get("geomean_ratio"),
            "nofib_norm_geomean": norm_value,
            "nofib_norm_source": norm_source,
            "nofib_norm_current": norm_current,
            "nofib_slow_geomean": slow_value,
            "nofib_slow_source": slow_source,
            "nofib_slow_current": slow_current,
            "summary": wave_summary_for_label(
                short, fallback_label=str(snap.get("label", ""))),
        })
    return rows


def _nofib_wave_cell_md(
    value: object, source_id: str | None, is_current: bool,
) -> str:
    """Per-wave NoFib speed cell: current geomean or ``last:`` fallback."""
    ratio = (
        float(value)
        if (isinstance(value, (int, float)) and not isinstance(value, bool)
            and math.isfinite(value) and value > 0)
        else None
    )
    if ratio is None:
        return "n/a"
    if is_current:
        return fmt_ratio(ratio)
    short = short_wave_label(str(source_id)) if source_id else "?"
    return f"{fmt_ratio(ratio)} (last: `{short}`)"


def _nofib_wave_cell_html(
    value: object, source_id: str | None, is_current: bool,
) -> str:
    """Per-wave NoFib speed cell HTML (current geomean or ``last:`` fallback)."""
    ratio = (
        float(value)
        if (isinstance(value, (int, float)) and not isinstance(value, bool)
            and math.isfinite(value) and value > 0)
        else None
    )
    if ratio is None:
        return "<td class='num'>n/a</td>"
    if is_current:
        return f"<td class='num'>{fmt_ratio(ratio)}</td>"
    short = short_wave_label(str(source_id)) if source_id else "?"
    return (
        f"<td class='num'>{fmt_ratio(ratio)} "
        f"(last: <code>{xml_escape(short)}</code>)</td>"
    )


def render_per_wave_markdown(snapshots: list[dict]) -> str:
    """Markdown ``## Per-wave optimizations`` section with geomeans."""
    rows = per_wave_rows(snapshots)
    if not rows:
        return ""
    lines = [
        "<details>",
        f"<summary><strong>Per-wave optimizations</strong> "
        f"({len(rows)} waves)</summary>",
        "",
        "## Per-wave optimizations",
        "",
        "_High-level compiler & RTS optimizations per wave, with that "
        "wave's ingested warm/cold/NoFib geomeans._",
        "",
        "| Wave | Commit | Warm geomean | Cold geomean | NoFib geomean | "
        "NoFib norm | NoFib slow | Optimizations |",
        "| --- | --- | --- | --- | --- | --- | --- | --- |",
    ]
    for row in rows:
        lines.append(
            f"| `{row['wave']}` | `{row['commit']}` | "
            f"{fmt_ratio(row['warm_geomean'])} | "
            f"{fmt_ratio(row['cold_geomean'])} | "
            f"{fmt_ratio(row['nofib_geomean'])} | "
            f"{_nofib_wave_cell_md(row.get('nofib_norm_geomean'), row.get('nofib_norm_source'), bool(row.get('nofib_norm_current')))} | "
            f"{_nofib_wave_cell_md(row.get('nofib_slow_geomean'), row.get('nofib_slow_source'), bool(row.get('nofib_slow_current')))} | "
            f"{format_inline_markdown(row['summary'])} |"
        )
    lines += [
        "",
        f"_Waves: {', '.join(r['wave'] for r in rows)}._",
        "",
        "</details>",
        "",
    ]
    return "\n".join(lines)


def render_per_wave_html(snapshots: list[dict]) -> str:
    """Styled HTML ``Per-wave optimizations`` section with geomeans."""
    rows = per_wave_rows(snapshots)
    if not rows:
        return ""
    cells = "".join(
        "<tr>"
        f"<td><code>{xml_escape(r['wave'])}</code></td>"
        f"<td><code>{xml_escape(r['commit'])}</code></td>"
        f"<td class='num'>{fmt_ratio(r['warm_geomean'])}</td>"
        f"<td class='num'>{fmt_ratio(r['cold_geomean'])}</td>"
        f"<td class='num'>{fmt_ratio(r['nofib_geomean'])}</td>"
        f"{_nofib_wave_cell_html(r.get('nofib_norm_geomean'), r.get('nofib_norm_source'), bool(r.get('nofib_norm_current')))}"
        f"{_nofib_wave_cell_html(r.get('nofib_slow_geomean'), r.get('nofib_slow_source'), bool(r.get('nofib_slow_current')))}"
        f"<td style='text-align:left'>{format_inline_html(r['summary'])}</td>"
        "</tr>"
        for r in rows
    )
    return (
        '<details class="fold-section">'
        f"<summary>Per-wave optimizations ({len(rows)} waves)</summary>"
        "<h2>Per-wave optimizations</h2>"
        '<p class="legend">High-level compiler &amp; RTS optimizations per '
        "wave, with that wave's ingested warm/cold/NoFib geomeans "
        "(norm/slow fall back to the latest earlier value when the wave "
        "did not ingest that speed). "
        "Full snapshot ids and commits stay in the Snapshots table above.</p>"
        "<table><tr><th>Wave</th><th>Commit</th><th>Warm geomean</th>"
        "<th>Cold geomean</th><th>NoFib geomean</th>"
        "<th>NoFib norm</th><th>NoFib slow</th>"
        "<th style='text-align:left'>Optimizations</th></tr>"
        f"{cells}</table>"
        "</details>"
    )


def _nofib_bearing(snapshots: list[dict]) -> list[dict]:
    """Snapshots with a non-empty ``nofib_summary`` (chronological)."""
    return [s for s in snapshots if isinstance(s.get("nofib_summary"), dict)
            and (s.get("nofib_summary") or {}).get("benchmarks")]


def _nofib_table_snapshots(snapshots: list[dict]) -> list[dict]:
    """Snapshots with an aggregate-verified ``nofib_summary`` (chronological).

    Unlike :func:`_nofib_bearing` (which requires per-benchmark points
    for the SVG strip plot), the Markdown/HTML tables only need the
    aggregate ``geomean_ratio``, so aggregate-only summaries (e.g. the
    repaired Wave 25 Temurin slot) still get a table row.
    """
    return [
        s for s in snapshots
        if isinstance(s.get("nofib_summary"), dict)
        and (s.get("nofib_summary") or {}).get("geomean_ratio") is not None
    ]


def svg_nofib_merged(snapshots: list[dict], width: int = 880) -> str:
    """Unified color-coded NoFib distribution across waves.

    Each NoFib-bearing snapshot gets its own hue-rotated color (airy
    light dots; every wave including the latest) and its own horizontal
    sub-lane inside every category row (``imaginary``, ``spectral``,
    ``shootout``, ``real``). Per-wave points render at the sub-lane
    center with a deterministic in-lane jitter; each wave's category
    geomean renders as a dark high-contrast vertical bar (same hue,
    white halo under-stroke) with a ``wave`` tooltip.
    """
    bearing = _nofib_bearing(snapshots)
    if not bearing:
        return "<p class='legend'>No per-benchmark nofib data.</p>"
    shorts = snapshot_short_labels(bearing)
    total = len(bearing)
    per_wave: list[dict] = []
    for snap in bearing:
        bench = (snap.get("nofib_summary") or {}).get("benchmarks") or {}
        by_cat: dict[str, list[tuple[str, float]]] = {}
        for name, info in bench.items():
            if not isinstance(info, dict):
                continue
            ratio = info.get("ratio")
            if (isinstance(ratio, (int, float))
                    and math.isfinite(ratio) and ratio > 0):
                by_cat.setdefault(
                    str(info.get("category", "unknown")), []).append(
                        (str(name), float(ratio)))
        per_wave.append({"by_cat": by_cat,
                         "geos": ((snap.get("nofib_summary") or {})
                                  .get("category_geomeans") or {})})
    cats = [c for c in NOFIB_CATEGORY_ORDER
            if any(c in w["by_cat"] for w in per_wave)]
    rest = sorted({c for w in per_wave for c in w["by_cat"]} - set(cats))
    cats += rest
    if not cats:
        return "<p class='legend'>No per-benchmark nofib data.</p>"
    all_ratios = [r for w in per_wave for vals in w["by_cat"].values()
                  for _, r in vals]
    if not all_ratios:
        return "<p class='legend'>No per-benchmark nofib data.</p>"
    lo = math.floor(math.log10(min(all_ratios)))
    hi = math.ceil(math.log10(max(all_ratios)))
    if hi <= lo:
        hi = lo + 1
    margin = {"l": 110, "r": 60, "t": 30, "b": 30}
    plot_w = width - margin["l"] - margin["r"]
    row_h = max(84, 16 + 10 * total)
    height = margin["t"] + margin["b"] + row_h * len(cats)

    def x_of(ratio: float) -> float:
        return margin["l"] + (math.log10(ratio) - lo) / (hi - lo) * plot_w

    parts = [
        f'<svg viewBox="0 0 {width} {height}" role="img" '
        'aria-label="merged nofib per-benchmark distribution across waves, '
        'log axis">'
    ]
    for tick in LOG_TICKS_HTML:
        if not (10 ** lo <= tick <= 10 ** hi):
            continue
        x = x_of(tick)
        parts.append(
            f'<line x1="{x:.1f}" y1="{margin["t"] - 6}" x2="{x:.1f}" '
            f'y2="{height - margin["b"] + 6}" stroke="#e5e7eb"/>'
            f'<text x="{x:.1f}" y="{margin["t"] - 12}" text-anchor="middle" '
            f'font-size="11" fill="#4b5563">{fmt_ratio(tick)}</text>'
        )
    lane_h = (row_h - 20) / total
    for ci, cat in enumerate(cats):
        y0 = margin["t"] + ci * row_h
        parts.append(
            f'<text x="{margin["l"] - 8}" y="{y0 + row_h / 2:.1f}" '
            'text-anchor="end" font-size="12" '
            f'fill="#1f2937">{xml_escape(cat)}</text>'
        )
        for wi in range(total):
            color = wave_nofib_color(wi, total)
            tick_color = wave_nofib_tick_color(wi, total)
            short = shorts[wi]
            lane_y = y0 + 10 + (wi + 0.5) * lane_h
            latest = wi == total - 1
            radius = "4" if latest else "3.5"
            opacity = "0.70" if latest else "0.55"
            pts = sorted(per_wave[wi]["by_cat"].get(cat, []),
                         key=lambda t: (t[1], t[0]))
            for name, ratio in pts:
                digest = int(hashlib.sha256(
                    f"{short}:{name}".encode()).hexdigest()[:8], 16)
                span = lane_h * 0.32
                jy = lane_y - span / 2 + (digest % 1000) / 1000.0 * span
                full_id = str(bearing[wi].get("id", ""))
                parts.append(
                    f'<circle cx="{x_of(ratio):.1f}" cy="{jy:.1f}" '
                    f'r="{radius}" fill="{color}" opacity="{opacity}">'
                    f"<title>{xml_escape(short)} {xml_escape(name)} "
                    f"({xml_escape(full_id)}): "
                    f"{fmt_ratio(ratio)}</title></circle>"
                )
            geo = per_wave[wi]["geos"].get(cat)
            if isinstance(geo, (int, float)) and geo > 0:
                gx = x_of(float(geo))
                tick_half = max(4.5, lane_h * 0.48)
                parts.append(
                    f'<line x1="{gx:.1f}" y1="{lane_y - tick_half:.1f}" '
                    f'x2="{gx:.1f}" y2="{lane_y + tick_half:.1f}" '
                    'stroke="#ffffff" stroke-width="5" '
                    'stroke-linecap="round"/>'
                    f'<line class="geomean-tick" '
                    f'x1="{gx:.1f}" y1="{lane_y - tick_half:.1f}" '
                    f'x2="{gx:.1f}" y2="{lane_y + tick_half:.1f}" '
                    f'stroke="{tick_color}" stroke-width="3" '
                    'stroke-linecap="round">'
                    f"<title>{xml_escape(short)} {xml_escape(cat)} geomean: "
                    f"{fmt_ratio(geo)}</title></line>"
                )
    parts.append("</svg>")
    return "".join(parts)


def nofib_legend_html(shorts: list[str]) -> str:
    """Color-coded wave legend for the merged NoFib SVG."""
    total = len(shorts)
    return (
        '<p class="legend">'
        + "".join(
            f'<span class="swatch" style="background:{wave_nofib_color(i, total)}; '
            f'border:1.5px solid {wave_nofib_tick_color(i, total)}">'
            "</span>"
            f"{xml_escape(short)}"
            for i, short in enumerate(shorts)
        )
        + " · light dots = per-benchmark ratios, dark vertical bars = "
        "category geomeans (hue-rotated by wave)</p>"
    )


def render_nofib_unified_markdown(snapshots: list[dict]) -> str:
    """Single ``4 · nofib distribution across waves`` Markdown section."""
    bearing = _nofib_bearing(snapshots)
    table_snaps = _nofib_table_snapshots(snapshots)
    if not bearing and not table_snaps:
        return ""
    shorts = snapshot_short_labels(table_snaps)
    lines = [
        "## 4 · nofib distribution across waves",
        "",
        "_Unified color-coded NoFib distribution: one sub-lane per wave in "
        "each category row (see HTML chart). Full snapshot ids stay in the "
        "Snapshots table. Denominator: 118 upstream GHC NoFib programs "
        "(15 imaginary + 35 real + 8 shootout + 60 spectral)._",
        "",
        "| Wave | Passed/Total | Overall geomean | p10 | p50 | p90 | "
        "imaginary | spectral | shootout | real | "
        "Compute geomean (inner) | AOT training / Startup |",
        "| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | "
        "--- | --- |",
    ]
    for short, snap in zip(shorts, table_snaps):
        nofib = snap.get("nofib_summary") or {}
        cats = nofib.get("category_geomeans") or {}
        inner = nofib.get("inner_geomean_ratio")
        inner_txt = (
            fmt_ratio(float(inner))
            if isinstance(inner, (int, float)) and math.isfinite(inner)
            else "—"
        )
        lines.append(
            f"| `{short}` | {nofib.get('passed')}/{nofib.get('total')} | "
            f"{fmt_ratio(nofib.get('geomean_ratio'))} | "
            f"{fmt_ratio(nofib.get('p10_ratio'))} | "
            f"{fmt_ratio(nofib.get('p50_ratio'))} | "
            f"{fmt_ratio(nofib.get('p90_ratio'))} | "
            f"{fmt_ratio(cats.get('imaginary'))} | "
            f"{fmt_ratio(cats.get('spectral'))} | "
            f"{fmt_ratio(cats.get('shootout'))} | "
            f"{fmt_ratio(cats.get('real'))} | "
            f"{inner_txt} | "
            f"{_nofib_aot_cell_text(nofib)} |"
        )
    lines.append("")
    return "\n".join(lines)


def render_nofib_unified_html(snapshots: list[dict]) -> str:
    """Single ``4 · nofib distribution across waves`` HTML section."""
    bearing = _nofib_bearing(snapshots)
    table_snaps = _nofib_table_snapshots(snapshots)
    if not bearing and not table_snaps:
        return ""
    table_shorts = snapshot_short_labels(table_snaps)
    rows = "".join(
        "<tr>"
        f"<td><code>{xml_escape(short)}</code></td>"
        f"<td class='num'>{(snap.get('nofib_summary') or {}).get('passed')}/"
        f"{(snap.get('nofib_summary') or {}).get('total')}</td>"
        f"<td class='num'>{fmt_ratio((snap.get('nofib_summary') or {}).get('geomean_ratio'))}</td>"
        f"<td class='num'>{fmt_ratio((snap.get('nofib_summary') or {}).get('p10_ratio'))}</td>"
        f"<td class='num'>{fmt_ratio((snap.get('nofib_summary') or {}).get('p50_ratio'))}</td>"
        f"<td class='num'>{fmt_ratio((snap.get('nofib_summary') or {}).get('p90_ratio'))}</td>"
        + "".join(
            f"<td class='num'>{fmt_ratio(((snap.get('nofib_summary') or {}).get('category_geomeans') or {}).get(cat))}</td>"
            for cat in ("imaginary", "spectral", "shootout", "real")
        )
        + "".join(
            f"<td class='num'>{xml_escape(_nofib_aot_cell_text(snap.get('nofib_summary') or {}))}</td>"
            if cat == "aot"
            else (
                "<td class='num'>"
                + (
                    fmt_ratio((snap.get('nofib_summary') or {}).get('inner_geomean_ratio'))
                    if isinstance((snap.get('nofib_summary') or {}).get('inner_geomean_ratio'), (int, float))
                    else "—"
                )
                + "</td>"
            )
            for cat in ("compute", "aot")
        )
        + "</tr>"
        for short, snap in zip(table_shorts, table_snaps)
    )
    return (
        "<h2>4 · nofib distribution across waves</h2>"
        "<p>Unified NoFib distribution across waves: each wave has its own "
        "hue-rotated color and sub-lane per category; light dots are "
        "per-benchmark ratios, dark vertical bars are per-wave category "
        "geomeans. Failed/oracle-mismatched benchmarks excluded. "
        "Compute (inner, excl. startup) and AOT training / startup are "
        "separate columns: AOT training is never in perf timings. "
        f"Denominator: {xml_escape(NOFIB_DENOMINATOR_NOTE)}.</p>"
        f"{nofib_legend_html(snapshot_short_labels(bearing))}"
        f"{svg_nofib_merged(snapshots)}"
        "<table><tr><th>Wave</th><th>Passed/Total</th>"
        "<th>Overall geomean</th><th>p10</th><th>p50</th><th>p90</th>"
        "<th>imaginary</th><th>spectral</th><th>shootout</th>"
        "<th>real</th><th>Compute geomean (inner)</th>"
        "<th>AOT training / Startup</th></tr>"
        f"{rows}</table>"
    )


# --------------------------------------------------------------------------
# NoFib speed stratification (fast / norm / slow)
# --------------------------------------------------------------------------

# Note [Lane 111 NoFib denominator]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# NoFib ``Passed/Total`` denominators count the 118 upstream GHC NoFib
# programs (15 imaginary + 35 real + 8 shootout + 60 spectral). A snapshot
# reporting ``114/118`` passed all but four of those programs
# byte-identical; the four missing never enter any geomean (INV-TEST-002,
# INV-TEST-003). Every rendered NoFib section names this denominator so
# readers never have to guess where ``118`` comes from.
# --------------------------------------------------------------------------

#: Upstream GHC NoFib program count by category (sums to 118).
NOFIB_UPSTREAM_BREAKDOWN: tuple[tuple[str, int], ...] = (
    ("imaginary", 15),
    ("real", 35),
    ("shootout", 8),
    ("spectral", 60),
)

#: Total upstream GHC NoFib programs (15 + 35 + 8 + 60).
NOFIB_UPSTREAM_TOTAL: int = sum(
    count for _, count in NOFIB_UPSTREAM_BREAKDOWN)

#: One-line denominator explainer embedded in every NoFib section.
NOFIB_DENOMINATOR_NOTE: str = (
    "118 upstream GHC NoFib programs "
    "(15 imaginary + 35 real + 8 shootout + 60 spectral)"
)

_STRAT_TEMURIN_SPEEDS: tuple[tuple[str, str], ...] = (
    ("fast", "nofib_summary"),
    ("norm", "nofib_norm_summary"),
    ("slow", "nofib_slow_summary"),
)
_STRAT_GRAAL_SPEEDS: tuple[tuple[str, str], ...] = (
    ("fast", "graal_nofib_summary"),
    ("norm", "graal_nofib_norm_summary"),
    ("slow", "graal_nofib_slow_summary"),
)

# Marginal slopes only use pairs with meaningful native work growth
# (mirrors scripts/analyze_nofib_scaling.py).
_MIN_NATIVE_DELTA_MS = 25.0

# Chart colors for stratified speeds (Temurin solid, GraalVM translucent).
_STRAT_SPEED_COLORS: dict[str, str] = {
    "fast": "#0f766e",
    "norm": "#0369a1",
    "slow": "#b45309",
}

# Chart 1 (longitudinal trend) NoFib speed series. Temurin speeds render
# solid, GraalVM speeds dashed; colors match the stratified chart so the
# same speed reads identically in both places. Series with no populated
# slot anywhere are skipped, so fast-only histories render byte-identically.
_NOFIB_TREND_SPEEDS: tuple[tuple[str, str, str, str, bool], ...] = (
    ("nofib_summary", "nofib", "NoFib fast (Temurin)", "fast", False),
    ("nofib_norm_summary", "nofib", "NoFib norm (Temurin)", "norm", False),
    ("nofib_slow_summary", "nofib", "NoFib slow (Temurin)", "slow", False),
    ("graal_nofib_summary", "nofib", "NoFib fast (GraalVM)", "fast", True),
    ("graal_nofib_norm_summary", "nofib",
     "NoFib norm (GraalVM)", "norm", True),
    ("graal_nofib_slow_summary", "nofib",
     "NoFib slow (GraalVM)", "slow", True),
)


def nofib_speed_slot_value(
    snapshots: list[dict], idx: int, slot: str,
) -> tuple[float | None, str | None, bool]:
    """``(geomean, source snapshot id, is_current)`` for a NoFib speed slot.

    Scans backwards from ``snapshots[idx]`` so a snapshot that has not
    ingested ``slot`` yet falls back to the latest non-null historical
    value instead of rendering blank. ``(None, None, False)`` when no
    snapshot at or before ``idx`` ever populated the slot.
    """
    if not snapshots or idx < 0:
        return None, None, False
    idx = min(idx, len(snapshots) - 1)
    current = snapshots[idx].get(slot) if isinstance(
        snapshots[idx], dict) else None
    current_geo = (
        current.get("geomean_ratio")
        if isinstance(current, dict) else None
    )
    if (isinstance(current_geo, (int, float))
            and not isinstance(current_geo, bool)
            and math.isfinite(current_geo) and current_geo > 0):
        snap_id = snapshots[idx].get("id")
        return float(current_geo), str(snap_id) if snap_id is not None else None, True
    for snap in reversed(snapshots[:idx]):
        if not isinstance(snap, dict):
            continue
        summary = snap.get(slot)
        geo = summary.get("geomean_ratio") if isinstance(
            summary, dict) else None
        if (isinstance(geo, (int, float)) and not isinstance(geo, bool)
                and math.isfinite(geo) and geo > 0):
            snap_id = snap.get("id")
            return float(geo), str(snap_id) if snap_id is not None else None, False
    return None, None, False


def _nofib_slot_coverage_by_source(
        snapshots: list[dict], source_id: str | None,
        slot: str) -> tuple[int, int] | None:
    """``(passed, total)`` coverage from the snapshot supplying a slot value."""
    if source_id is None:
        return None
    for snap in snapshots:
        if not isinstance(snap, dict):
            continue
        if str(snap.get("id")) != str(source_id):
            continue
        return _nofib_summary_coverage(snap.get(slot))
    return None


def _is_partial_coverage(coverage: tuple[int, int] | None) -> bool:
    """True when coverage is known and short of full (``N < M``)."""
    return (coverage is not None and coverage[1] > 0
            and coverage[0] < coverage[1])


def nofib_speed_kpi_rows(snapshots: list[dict]) -> list[dict]:
    """Six ``(runtime x speed)`` rows anchored on the latest snapshot.

    Every row carries the latest snapshot's geomean when present, else the
    latest non-null historical value (``is_current=False``) or ``None``
    when the speed was never ingested. Each row also carries the
    ``(passed, total)`` coverage of the snapshot that supplied its value
    (``None`` when unknown). Callers render ``[]`` as nothing so
    NoFib-free histories stay byte-identical.
    """
    if not snapshots:
        return []
    idx = len(snapshots) - 1
    rows: list[dict] = []
    for speed, slot in _STRAT_TEMURIN_SPEEDS:
        value, source_id, is_current = nofib_speed_slot_value(
            snapshots, idx, slot)
        rows.append({
            "runtime": "Temurin", "speed": speed, "slot": slot,
            "value": value, "source_id": source_id,
            "is_current": is_current,
            "coverage": _nofib_slot_coverage_by_source(
                snapshots, source_id, slot),
        })
    for speed, slot in _STRAT_GRAAL_SPEEDS:
        value, source_id, is_current = nofib_speed_slot_value(
            snapshots, idx, slot)
        rows.append({
            "runtime": "GraalVM", "speed": speed, "slot": slot,
            "value": value, "source_id": source_id,
            "is_current": is_current,
            "coverage": _nofib_slot_coverage_by_source(
                snapshots, source_id, slot),
        })
    if not any(r["value"] is not None for r in rows):
        return []
    return rows


def _nofib_speed_source_md(row: dict, latest_id: object) -> str:
    value = row.get("value")
    if value is None:
        return "— (never run)"
    source_id = row.get("source_id")
    if row.get("is_current"):
        return f"`{source_id}` (current)"
    short = short_wave_label(
        str(source_id)) if source_id is not None else "?"
    return f"last: {fmt_ratio(value)} @ `{short}`"


def _coverage_suffix_md(coverage: tuple[int, int] | None) -> str:
    """``" (N/M · partial)"`` annotation, else ``""``."""
    if _is_partial_coverage(coverage):
        assert coverage is not None
        return f" ({coverage[0]}/{coverage[1]}{_PARTIAL_PILL_SUFFIX})"
    return ""


def render_nofib_speed_kpi_markdown(snapshots: list[dict]) -> str:
    """``1b · NoFib speed geomeans`` Markdown KPI strip (``""`` when empty)."""
    rows = nofib_speed_kpi_rows(snapshots)
    if not rows:
        return ""
    latest_id = snapshots[-1].get("id") if snapshots else None
    lines = [
        "## 1b · NoFib speed geomeans (`fast` / `norm` / `slow`)",
        "",
        "_NoFib geomean per input-size speed on the latest snapshot. "
        "`last: <val> (<wave>)` falls back to the latest non-null "
        "historical value when the newest snapshot has not ingested that "
        "speed yet (e.g. `slow` still awaiting its campaign). "
        "`fast` is the canonical longitudinal slot. "
        "Denominator: 118 upstream GHC NoFib programs "
        "(15 imaginary + 35 real + 8 shootout + 60 spectral)._",
        "",
        "| Runtime | Speed | Geomean | Source |",
        "| --- | --- | --- | --- |",
    ]
    for row in rows:
        lines.append(
            f"| {row['runtime']} | `{row['speed']}` | "
            f"{fmt_ratio(row['value'])}"
            f"{_coverage_suffix_md(row.get('coverage'))} | "
            f"{_nofib_speed_source_md(row, latest_id)} |"
        )
    lines += [""]
    return "\n".join(lines)


def render_nofib_speed_kpi_html(snapshots: list[dict]) -> str:
    """``1b · NoFib speed geomeans`` HTML KPI strip (``""`` when empty)."""
    rows = nofib_speed_kpi_rows(snapshots)
    if not rows:
        return ""
    pills = []
    for row in rows:
        partial = _is_partial_coverage(row.get("coverage"))
        if row["value"] is None:
            pill_text = (f"{row['runtime']} {row['speed']}: "
                         "— (never run)")
        elif row["is_current"]:
            pill_text = (f"{row['runtime']} {row['speed']}: "
                         f"{fmt_ratio(row['value'])}")
        else:
            source_id = row.get("source_id")
            short = short_wave_label(
                str(source_id)) if source_id is not None else "?"
            pill_text = (f"{row['runtime']} {row['speed']}: last "
                         f"{fmt_ratio(row['value'])} @ {short}")
        if partial:
            coverage = row.get("coverage")
            assert coverage is not None
            pill_text += (f" ({coverage[0]}/{coverage[1]}"
                          f"{_PARTIAL_PILL_SUFFIX})")
        if partial:
            style = ('display:inline-block;padding:2px 10px;'
                     'border-radius:9999px;background:#fffbeb;'
                     'border:1px solid #f59e0b;color:#92400e;'
                     'font-weight:600;font-size:0.82rem;')
        else:
            style = ('display:inline-block;padding:2px 10px;'
                     'border-radius:9999px;background:#f3f4f6;'
                     'border:1px solid #e5e7eb;font-weight:600;'
                     'font-size:0.82rem;')
        pills.append(
            f'<span style="{style}'
            f'margin:2px 4px 2px 0">{xml_escape(pill_text)}</span>'
        )
    body = "".join(
        "<tr>"
        f"<td>{xml_escape(str(row['runtime']))}</td>"
        f"<td><code>{xml_escape(str(row['speed']))}</code></td>"
        f"<td class='num'>{fmt_ratio(row['value'])}"
        f"{xml_escape(_coverage_suffix_md(row.get('coverage')))}</td>"
        f"<td style='text-align:left'>{xml_escape(_nofib_speed_source_md(row, snapshots[-1].get('id') if snapshots else None))}</td>"
        "</tr>"
        for row in rows
    )
    return (
        "<h2>1b · NoFib speed geomeans (fast / norm / slow)</h2>"
        "<p>NoFib geomean per input-size speed on the latest snapshot; "
        "<code>last:</code> falls back to the latest non-null historical "
        "value when the newest snapshot has not ingested that speed yet. "
        f"Denominator: {xml_escape(NOFIB_DENOMINATOR_NOTE)}.</p>"
        f"<p>{''.join(pills)}</p>"
        "<table><tr><th>Runtime</th><th>Speed</th><th>Geomean</th>"
        "<th style='text-align:left'>Source</th></tr>"
        f"{body}</table>"
    )


def _nofib_aot_cell_text(summary: dict) -> str:
    """``AOT training / startup`` cell text (``—`` when pre-split)."""
    aot = summary.get("aot")
    train_txt = "—"
    if isinstance(aot, dict):
        train = aot.get("aot_train_ms")
        if isinstance(train, (int, float)) and math.isfinite(train):
            train_txt = f"{fmt_ms(float(train))} ({aot.get('aot_mode', 'unknown')})"
    startup = summary.get("median_jvm_startup_ms")
    startup_txt = (
        fmt_ms(float(startup))
        if isinstance(startup, (int, float)) and math.isfinite(startup)
        else "—"
    )
    if train_txt == "—" and startup_txt == "—":
        return "— (pre-split wall only)"
    return f"train {train_txt} / startup {startup_txt}"


def render_nofib_compute_aot_markdown(snapshots: list[dict]) -> str:
    """``1c · NoFib compute vs AOT training & startup`` Markdown card."""
    bearing = [s for s in snapshots if isinstance(s.get("nofib_summary"), dict)]
    if not bearing:
        return ""
    snap = bearing[-1]
    summary = snap.get("nofib_summary") or {}
    short = short_wave_label(str(snap.get("id", "")))
    inner = summary.get("inner_geomean_ratio")
    inner_txt = (
        fmt_ratio(float(inner))
        if isinstance(inner, (int, float)) and math.isfinite(inner)
        else "— (pre-split wall only)"
    )
    lines = [
        "## 1c · NoFib compute vs AOT training & startup",
        "",
        "_Compute (inner, excl. JVM/AOT startup) and AOT training / "
        "startup overhead are two SEPARATE values: AOT training is never "
        "in perf timings. `— (pre-split wall only)` marks snapshots "
        "ingested before the split (their wall geomean stays authoritative; "
        "nothing is fabricated)._",
        "",
        "| Wave | Compute geomean (inner, excl. startup) | "
        "Median JVM startup | AOT training |",
        "| --- | --- | --- | --- |",
        f"| `{short}` | {inner_txt} | "
        f"{fmt_ms(summary.get('median_jvm_startup_ms')) if isinstance(summary.get('median_jvm_startup_ms'), (int, float)) else '— (pre-split wall only)'} | "
        f"{_nofib_aot_cell_text(summary)} |",
        "",
    ]
    return "\n".join(lines)


def render_nofib_compute_aot_html(snapshots: list[dict]) -> str:
    """``1c · NoFib compute vs AOT training & startup`` HTML card."""
    bearing = [s for s in snapshots if isinstance(s.get("nofib_summary"), dict)]
    if not bearing:
        return ""
    snap = bearing[-1]
    summary = snap.get("nofib_summary") or {}
    short = xml_escape(short_wave_label(str(snap.get("id", ""))))
    inner = summary.get("inner_geomean_ratio")
    inner_txt = (
        fmt_ratio(float(inner))
        if isinstance(inner, (int, float)) and math.isfinite(inner)
        else "— (pre-split wall only)"
    )
    startup = summary.get("median_jvm_startup_ms")
    startup_txt = (
        fmt_ms(float(startup))
        if isinstance(startup, (int, float)) and math.isfinite(startup)
        else "— (pre-split wall only)"
    )
    return (
        "<h2>1c · NoFib compute vs AOT training &amp; startup</h2>"
        "<p>Compute (inner, excl. JVM/AOT startup) and AOT training / "
        "startup overhead are two separate values: AOT training is never "
        "in perf timings. “— (pre-split wall only)” marks snapshots "
        "ingested before the split.</p>"
        "<table><tr><th>Wave</th>"
        "<th>Compute geomean (inner, excl. startup)</th>"
        "<th>Median JVM startup</th><th>AOT training</th></tr>"
        f"<tr><td><code>{short}</code></td>"
        f"<td class='num'>{xml_escape(inner_txt)}</td>"
        f"<td class='num'>{xml_escape(startup_txt)}</td>"
        f"<td class='num'>{xml_escape(_nofib_aot_cell_text(summary))}</td>"
        "</tr></table>"
    )


def _nofib_trend_series(
    snapshots: list[dict],
) -> list[tuple[str, str, str, str, bool, list[float | None]]]:
    """NoFib speed series with at least one populated point (Chart 1)."""
    out: list[tuple[str, str, str, str, bool, list[float | None]]] = []
    for slot, family, label, speed, dashed in _NOFIB_TREND_SPEEDS:
        values: list[float | None] = []
        for snap in snapshots:
            summary = snap.get(slot) if isinstance(snap, dict) else None
            geo = summary.get("geomean_ratio") if isinstance(
                summary, dict) else None
            values.append(
                float(geo)
                if (isinstance(geo, (int, float))
                    and not isinstance(geo, bool)
                    and math.isfinite(geo) and geo > 0)
                else None
            )
        if any(v is not None for v in values):
            out.append((slot, family, label, speed, dashed, values))
    return out


def _nofib_trend_legend_swatches_html(snapshots: list[dict]) -> str:
    """Legend swatches for Chart 1 NoFib speed series (``""`` when none)."""
    series = _nofib_trend_series(snapshots)
    if not series:
        return ""
    bits = []
    for _, _, label, speed, dashed, _ in series:
        color = _STRAT_SPEED_COLORS[speed]
        style = (
            f"background:{color}" if not dashed
            else f"border:2px dashed {color};background:#fff"
        )
        bits.append(
            f'<span class="swatch" style="{style}"></span>'
            f"{xml_escape(label)}"
        )
    return " · " + "".join(bits)


def _strat_summary_present(summary: object) -> bool:
    """True when a NoFib speed slot carries renderable data."""
    return isinstance(summary, dict) and (
        bool(summary.get("benchmarks"))
        or summary.get("geomean_ratio") is not None
    )


def _snapshot_stratified_summaries(
    snapshot: dict,
) -> tuple[dict[str, dict], dict[str, dict]]:
    """``(temurin, graal)`` speed to summary maps for one snapshot."""
    temurin: dict[str, dict] = {}
    for speed, slot in _STRAT_TEMURIN_SPEEDS:
        summary = snapshot.get(slot)
        if _strat_summary_present(summary):
            temurin[speed] = summary
    graal: dict[str, dict] = {}
    for speed, slot in _STRAT_GRAAL_SPEEDS:
        summary = snapshot.get(slot)
        if _strat_summary_present(summary):
            graal[speed] = summary
    return temurin, graal


def _snapshot_has_stratified_nofib(snapshot: dict) -> bool:
    """True when a snapshot carries any ``norm``/``slow`` NoFib slot."""
    if not isinstance(snapshot, dict):
        return False
    for _, slot in _STRAT_TEMURIN_SPEEDS[1:] + _STRAT_GRAAL_SPEEDS[1:]:
        if _strat_summary_present(snapshot.get(slot)):
            return True
    return False


def _stratified_snapshots(snapshots: list[dict]) -> list[dict]:
    """Snapshots carrying any ``norm``/``slow`` NoFib slot (chronological)."""
    return [s for s in snapshots if _snapshot_has_stratified_nofib(s)]


def _stratified_scaling_rows(
    fast_bench: dict,
    norm_bench: dict,
    slow_bench: dict,
    *,
    min_native_delta_ms: float = _MIN_NATIVE_DELTA_MS,
) -> list[dict]:
    """Paired multi-speed scaling rows (outermost available pair).

    Mirrors ``scripts/analyze_nofib_scaling.compute_scaling_rows`` but
    operates on ledger summary ``benchmarks`` maps (keyed by benchmark
    name, carrying ``native_ms`` / ``jvm_ms`` / ``ratio``): ``lo`` is the
    ``fast`` (else ``norm``) cell, ``hi`` is the ``slow`` (else ``norm``)
    cell. ``marginal_ratio`` cancels the fixed cold-start offset on both
    sides; ``amplification`` is ``(jvm_hi/jvm_lo)/(nat_hi/nat_lo)``.
    """
    names = sorted(set(fast_bench) | set(norm_bench) | set(slow_bench))
    rows: list[dict] = []
    for name in names:
        fast = fast_bench.get(name)
        norm = norm_bench.get(name)
        slow = slow_bench.get(name)
        lo = fast if isinstance(fast, dict) else norm
        hi = slow if isinstance(slow, dict) else norm
        nat_scale = None
        jvm_scale = None
        amp = None
        marginal = None
        if isinstance(lo, dict) and isinstance(hi, dict) and lo is not hi:
            lo_nat = lo.get("native_ms")
            lo_jvm = lo.get("jvm_ms")
            hi_nat = hi.get("native_ms")
            hi_jvm = hi.get("jvm_ms")
            if all(
                isinstance(v, (int, float)) and math.isfinite(v) and v > 0
                for v in (lo_nat, lo_jvm, hi_nat, hi_jvm)
            ):
                nat_scale = hi_nat / lo_nat
                jvm_scale = hi_jvm / lo_jvm
                if nat_scale > 0:
                    amp = jvm_scale / nat_scale
                if hi_nat - lo_nat >= min_native_delta_ms:
                    marginal = (hi_jvm - lo_jvm) / (hi_nat - lo_nat)
        rows.append({
            "benchmark": name,
            "fast": fast if isinstance(fast, dict) else None,
            "norm": norm if isinstance(norm, dict) else None,
            "slow": slow if isinstance(slow, dict) else None,
            "native_scale": nat_scale,
            "jvm_scale": jvm_scale,
            "amplification": amp,
            "marginal_ratio": marginal,
        })
    rows.sort(
        key=lambda x: (
            -(x["marginal_ratio"]
              if x["marginal_ratio"] is not None else -1e9),
            -(x["amplification"]
              if x["amplification"] is not None else -1e9),
            x["benchmark"],
        )
    )
    return rows


# Note [Lane 111 missing multi-speed cells]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Historical ledger summaries store only byte-identical *passing*
# benchmarks per speed (``summary["benchmarks"]``), so a benchmark absent
# at one speed usually carries no recorded cause. :func:`_strat_missing_reason`
# is honest about that: it surfaces a specific ``blocked`` /
# ``compile-failed`` / ``jvm-run-failed`` / ``timeout`` badge only when the
# speed summary actually records per-benchmark failure metadata (raw
# ``results`` lists or ``failures``/``statuses`` maps from newer
# ``run_nofib.py`` payloads); otherwise it renders ``unpaired
# (blocked/timeout)`` (speed ingested but benchmark absent) or
# ``not paired`` (speed never ingested, so no pair could form) — never a
# fabricated specific error (INV-TEST-002).
# --------------------------------------------------------------------------

#: Summary keys that may carry per-benchmark failure metadata.
_STRAT_FAILURE_METADATA_KEYS: tuple[str, ...] = (
    "results",
    "failures",
    "failed",
    "failed_benchmarks",
    "benchmark_statuses",
    "statuses",
    "blocked",
    "blocked_benchmarks",
    "timeouts",
    "compile_failures",
)


def _strat_lookup_bench_status(
    summary: dict, benchmark: str,
) -> str | None:
    """Recorded failure status for ``benchmark``, else None (pure).

    Tolerant of newer ``run_nofib.py`` payload shapes: raw ``results``
    lists (``{"benchmark": ..., "status": ...}``) and ``{name: status}``
    maps under any of :data:`_STRAT_FAILURE_METADATA_KEYS`, plus bare
    name lists (treated as recorded-but-unspecified failures).
    """
    if not isinstance(summary, dict):
        return None
    for key in _STRAT_FAILURE_METADATA_KEYS:
        meta = summary.get(key)
        if isinstance(meta, dict) and benchmark in meta:
            status = meta[benchmark]
            if isinstance(status, dict):
                for sub in ("status", "blocker", "note", "reason"):
                    if isinstance(status.get(sub), str):
                        return str(status[sub])
                return "blocked"
            if isinstance(status, str) and status.strip():
                return status.strip()
            return "blocked"
        if isinstance(meta, (list, tuple)):
            for entry in meta:
                if isinstance(entry, dict) and entry.get("benchmark") == benchmark:
                    for sub in ("status", "blocker", "note", "reason"):
                        if isinstance(entry.get(sub), str):
                            return str(entry[sub])
                    return "blocked"
                if isinstance(entry, str) and entry == benchmark:
                    return "blocked"
    return None


def _strat_missing_reason(
    benchmark: str, speed: str,
    summaries_by_speed: dict[str, dict] | None,
) -> tuple[str, str]:
    """``(badge label, hover tooltip)`` for a benchmark absent at a speed.

    ``not paired`` when the speed was never ingested (no pair could be
    formed); a specific ``blocked`` / ``compile-failed`` /
    ``jvm-run-failed`` / ``timeout`` label only when snapshot metadata
    records that cause; otherwise the honest generic
    ``unpaired (blocked/timeout)`` (INV-TEST-002: never fabricated).
    """
    summary = (
        summaries_by_speed.get(speed)
        if isinstance(summaries_by_speed, dict) else None
    )
    if not isinstance(summary, dict):
        return (
            "not paired",
            f"{benchmark} at {speed}: speed not ingested in this "
            "snapshot, so no multi-speed pair could be formed",
        )
    recorded = _strat_lookup_bench_status(summary, benchmark)
    if recorded is None:
        return (
            "unpaired (blocked/timeout)",
            f"{benchmark} at {speed}: absent from this speed's passing "
            "set with no recorded cause (historical snapshots store "
            "only passing benchmarks; never fabricated, INV-TEST-002)",
        )
    lowered = recorded.lower()
    if "timeout" in lowered or "timed out" in lowered or "deadline" in lowered:
        label = "timeout"
    elif "compile" in lowered and (
        "fail" in lowered or "error" in lowered
    ):
        label = "compile-failed"
    elif "jvm-run-failed" in lowered or "jvm_run" in lowered:
        label = "jvm-run-failed"
    elif "missing-prerequisite" in lowered or "not-run" in lowered or (
        "not run" in lowered
    ):
        label = "not paired"
    else:
        label = "blocked"
    return (
        label,
        f"{benchmark} at {speed}: {recorded}",
    )


#: One-line legend explaining multi-speed missing cells (HTML + Markdown).
_STRAT_MISSING_CELLS_LEGEND_MD: str = (
    "Missing cells: `not paired` = speed never ingested here, so no pair "
    "could be formed; `blocked` / `compile-failed` / `jvm-run-failed` / "
    "`timeout` = recorded failure cause; `unpaired (blocked/timeout)` = "
    "absent from this speed's passing set with no recorded cause "
    "(historical snapshots store only passing benchmarks; never "
    "fabricated, INV-TEST-002)."
)


def _strat_missing_badge_html(label: str, tooltip: str) -> str:
    """Missing-cell badge (amber for failures, grey for never-ingested)."""
    if label == "not paired":
        style = ("background:#f3f4f6;color:#374151;border:1px solid #d1d5db;")
    else:
        style = ("background:#fef3c7;color:#92400e;border:1px solid #f59e0b;")
    return (
        f"<span style='display:inline-block;padding:1px 8px;"
        f"border-radius:9999px;font-weight:600;{style}' "
        f"title='{xml_escape(tooltip)}'>{xml_escape(label)}</span>"
    )


def _strat_speed_cell_md(
    cell: dict | None, missing_text: str = "—",
) -> str:
    """``nat / jvm (ratio)`` cell text (``missing_text`` when absent)."""
    if not isinstance(cell, dict):
        return missing_text
    ratio = cell.get("ratio")
    ratio_txt = fmt_ratio(ratio) if isinstance(
        ratio, (int, float)) else "—"
    native = cell.get("native_ms")
    jvm = cell.get("jvm_ms")
    if (
        isinstance(native, (int, float)) and math.isfinite(native)
        and isinstance(jvm, (int, float)) and math.isfinite(jvm)
    ):
        return f"`{native:.0f}ms` / `{jvm:.0f}ms` (`{ratio_txt}`)"
    return f"`{ratio_txt}`" if ratio_txt != "n/a" else missing_text


def _strat_summary_row_md(
    speed: str, runtime: str, summary: dict,
) -> str:
    """One ``Speed | Runtime | ...`` Markdown table row."""
    cats = summary.get("category_geomeans") or {}
    p10 = summary.get("p10_ratio")
    p50 = summary.get("p50_ratio")
    p90 = summary.get("p90_ratio")
    return (
        f"| `{speed}` | {runtime} | {summary.get('passed')}/"
        f"{summary.get('total')} | "
        f"{fmt_ratio(summary.get('geomean_ratio'))}"
        f"{_coverage_suffix_md(_nofib_summary_coverage(summary))} | "
        f"{fmt_log10(summary.get('log10_geomean_ratio'))} | "
        f"{fmt_ratio(p10)} / {fmt_ratio(p50)} / {fmt_ratio(p90)} | "
        f"{fmt_ratio(cats.get('imaginary'))} | "
        f"{fmt_ratio(cats.get('real'))} | "
        f"{fmt_ratio(cats.get('shootout'))} | "
        f"{fmt_ratio(cats.get('spectral'))} |"
    )


def _strat_fallback_summary_row_md(
    snapshots: list[dict], speed: str, runtime: str, slot: str,
) -> str:
    """One fallback ``Speed | Runtime | ...`` Markdown row (slot not ingested).

    Shows the latest earlier value (``last: <val> @ <wave>``) instead of a
    bare ``—`` so a missing `slow` ingest stays visibly surfaced.
    """
    value, source_id, _ = nofib_speed_slot_value(
        snapshots, len(snapshots) - 1, slot)
    if value is None:
        geo_cell = "— (never run)"
    else:
        short = short_wave_label(str(source_id))
        fallback_cov = _nofib_slot_coverage_by_source(
            snapshots, source_id, slot)
        geo_cell = (f"last: {fmt_ratio(value)} @ `{short}`"
                    f"{_coverage_suffix_md(fallback_cov)}")
    return (
        f"| `{speed}` | {runtime} | — | {geo_cell} | — | — | — | — | — | — |"
    )


def render_nofib_stratified_markdown(snapshots: list[dict]) -> str:
    """``NoFib Stratified by Speed`` Markdown section (``""`` when fast-only)."""
    strat_snaps = _stratified_snapshots(snapshots)
    if not strat_snaps:
        return ""
    latest = snapshots[-1]
    temurin, graal = _snapshot_stratified_summaries(latest)
    lines = [
        "## 4b · NoFib speed stratification (`fast` / `norm` / `slow`)",
        "",
        "_Temurin and GraalVM NoFib geomeans stratified by input-size "
        "speed. `fast` is the canonical longitudinal slot; `norm` / "
        "`slow` grow input sizes to cancel cold-start effects (marginal "
        "`ΔJVM/ΔNat`) and expose superlinear RTS/GC scaling. Speeds missing "
        "on the latest snapshot show the latest earlier value (`last:`) or "
        "an explicit never-run note. Denominator: 118 upstream GHC NoFib "
        "programs (15 imaginary + 35 real + 8 shootout + 60 spectral)._",
        "",
        "### Speed-stratified summary "
        f"(latest snapshot: `{latest.get('id')}`)",
        "",
        "| Speed | Runtime | Passed / Total | Geomean | log10 | "
        "p10 / p50 / p90 | imaginary | real | shootout | spectral |",
        "| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |",
    ]
    for speed in ("fast", "norm", "slow"):
        if speed in temurin:
            lines.append(_strat_summary_row_md(
                speed, "Temurin", temurin[speed]))
        else:
            lines.append(_strat_fallback_summary_row_md(
                snapshots, speed, "Temurin",
                _NOFIB_SPEED_SLOTS[("temurin", speed)]))
        if speed in graal:
            lines.append(_strat_summary_row_md(
                speed, "GraalVM", graal[speed]))
        else:
            lines.append(_strat_fallback_summary_row_md(
                snapshots, speed, "GraalVM",
                _NOFIB_SPEED_SLOTS[("graal", speed)]))
    lines += [
        "",
        "### Longitudinal speed-stratified history",
        "",
        "| Snapshot | Commit | fast Geomean | norm Geomean | slow Geomean | "
        "Graal fast | Graal norm | Graal slow |",
        "| --- | --- | --- | --- | --- | --- | --- | --- |",
    ]
    for snap in snapshots:
        snap_temurin, snap_graal = _snapshot_stratified_summaries(snap)
        lines.append(
            f"| `{snap.get('id')}` | `{snap.get('commit')}` | "
            f"{fmt_ratio((snap_temurin.get('fast') or {}).get('geomean_ratio'))} | "
            f"{fmt_ratio((snap_temurin.get('norm') or {}).get('geomean_ratio'))} | "
            f"{fmt_ratio((snap_temurin.get('slow') or {}).get('geomean_ratio'))} | "
            f"{fmt_ratio((snap_graal.get('fast') or {}).get('geomean_ratio'))} | "
            f"{fmt_ratio((snap_graal.get('norm') or {}).get('geomean_ratio'))} | "
            f"{fmt_ratio((snap_graal.get('slow') or {}).get('geomean_ratio'))} |"
        )
    speeds_present = [s for s in ("fast", "norm", "slow") if s in temurin]
    if len(speeds_present) >= 2:
        rows = _stratified_scaling_rows(
            temurin.get("fast", {}).get("benchmarks") or {},
            temurin.get("norm", {}).get("benchmarks") or {},
            temurin.get("slow", {}).get("benchmarks") or {},
        )
        sub_native = [
            r for r in rows
            if (r["marginal_ratio"] is not None
                and r["marginal_ratio"] <= 2.5)
            or (r["amplification"] is not None
                and r["amplification"] < 0.85)
        ]
        sub_native.sort(key=lambda r: (
            r["marginal_ratio"] is None,
            r["marginal_ratio"]
            if r["marginal_ratio"] is not None else float("inf"),
            -(r["amplification"]
              if r["amplification"] is not None else -1e9),
            r["benchmark"],
        ))
        sub_native = sub_native[:15]
        superlinear = [
            r for r in rows
            if r["amplification"] is not None
            and r["amplification"] >= 1.5
        ]
        seen = {id(r) for r in superlinear}
        by_marginal = sorted(
            (r for r in rows if r["marginal_ratio"] is not None),
            key=lambda r: (-r["marginal_ratio"], r["benchmark"]),
        )
        for row in by_marginal:
            if len(superlinear) >= 15:
                break
            if id(row) not in seen:
                superlinear.append(row)
                seen.add(id(row))
        superlinear.sort(key=lambda r: (
            r["marginal_ratio"] is None,
            -(r["marginal_ratio"]
              if r["marginal_ratio"] is not None else 0.0),
            r["benchmark"],
        ))
        lines += [
            "",
            "### Asymptotic input-size scaling & superlinearity "
            "stratification (`fast` → `norm` → `slow`)",
            "",
            "_Marginal `ΔJVM/ΔNat` cancels the fixed cold-process startup "
            "offset on both sides (pairs with native growth "
            f"`>= {_MIN_NATIVE_DELTA_MS:.0f}ms`); `Amp = "
            "(JVM_hi/JVM_lo)/(Nat_hi/Nat_lo)`._",
            "",
            "#### Sub-native / sublinear scaling highlights "
            "(marginal `ΔJVM/ΔNat <= 2.5x` or `Amp < 0.85x`, top 15)",
            "",
        ]
        if sub_native:
            for row in sub_native:
                marginal_txt = (
                    f"`{row['marginal_ratio']:.2f}x`"
                    if row["marginal_ratio"] is not None else "—"
                )
                amp_txt = (
                    f", Amp `{row['amplification']:.2f}x`"
                    if row["amplification"] is not None else ""
                )
                lines.append(
                    f"- `{row['benchmark']}`: marginal "
                    f"{marginal_txt}{amp_txt}"
                )
        else:
            lines.append(
                "- _No sub-native pairs at the current thresholds._")
        lines += [
            "",
            "#### Superlinear / high-slope outliers "
            "(`Amp >= 1.5x` or top 15 by marginal `ΔJVM/ΔNat`)",
            "",
        ]
        if superlinear:
            for row in superlinear:
                amp_txt = (
                    f"`{row['amplification']:.2f}x`"
                    if row["amplification"] is not None else "—"
                )
                marginal_txt = (
                    f", marginal `{row['marginal_ratio']:.2f}x`"
                    if row["marginal_ratio"] is not None else ""
                )
                lines.append(
                    f"- `{row['benchmark']}`: Amp {amp_txt}{marginal_txt}"
                )
        else:
            lines.append(
                "- _No superlinear pairs at the current thresholds._")
        lines += [
            "",
            "<details>",
            "<summary><strong>All paired multi-speed NoFib benchmarks "
            f"({len(rows)})</strong></summary>",
            "",
            _STRAT_MISSING_CELLS_LEGEND_MD,
            "",
            "| Benchmark | fast (nat/jvm/ratio) | norm (nat/jvm/ratio) | "
            "slow (nat/jvm/ratio) | Nat Scale | JVM Scale | Amp | "
            "Marginal ΔJVM/ΔNat |",
            "| --- | --- | --- | --- | --- | --- | --- | --- |",
        ]
        for row in rows:
            nat_scale = row["native_scale"]
            jvm_scale = row["jvm_scale"]
            amp = row["amplification"]
            marginal = row["marginal_ratio"]
            lines.append(
                f"| `{row['benchmark']}` | "
                f"{_strat_speed_cell_md(row['fast'], _strat_missing_reason(row['benchmark'], 'fast', temurin)[0])} | "
                f"{_strat_speed_cell_md(row['norm'], _strat_missing_reason(row['benchmark'], 'norm', temurin)[0])} | "
                f"{_strat_speed_cell_md(row['slow'], _strat_missing_reason(row['benchmark'], 'slow', temurin)[0])} | "
                f"{f'`{nat_scale:.2f}x`' if nat_scale is not None else '—'} | "
                f"{f'`{jvm_scale:.2f}x`' if jvm_scale is not None else '—'} | "
                f"{f'`{amp:.2f}x`' if amp is not None else '—'} | "
                f"{f'**`{marginal:.2f}x`**' if marginal is not None else '—'} |"
            )
        lines += ["", "</details>", ""]
    lines.append("")
    return "\n".join(lines)


def svg_nofib_stratified(
    temurin: dict[str, dict],
    graal: dict[str, dict],
    width: int = 880,
) -> str:
    """Grouped log10 chart of speed-stratified geomeans.

    One row for the overall geomean plus one row per NoFib category
    (``imaginary``, ``real``, ``shootout``, ``spectral``); each present
    ``(runtime, speed)`` pair renders a dot at its geomean (Temurin
    solid, GraalVM translucent).
    """
    series: list[tuple[str, str, str, dict, float | None]] = []
    coverages: dict[str, tuple[int, int] | None] = {}
    for speed in ("fast", "norm", "slow"):
        if speed in temurin:
            geo = temurin[speed].get("geomean_ratio")
            series.append((
                f"Temurin {speed}", _STRAT_SPEED_COLORS[speed], "1.0",
                temurin[speed].get("category_geomeans") or {},
                float(geo) if isinstance(geo, (int, float)) and geo > 0
                else None,
            ))
            coverages[f"Temurin {speed}"] = _nofib_summary_coverage(
                temurin[speed])
        if speed in graal:
            geo = graal[speed].get("geomean_ratio")
            series.append((
                f"GraalVM {speed}", _STRAT_SPEED_COLORS[speed], "0.45",
                graal[speed].get("category_geomeans") or {},
                float(geo) if isinstance(geo, (int, float)) and geo > 0
                else None,
            ))
            coverages[f"GraalVM {speed}"] = _nofib_summary_coverage(
                graal[speed])
    overall: dict[str, float | None] = {
        label: geo for label, _, _, _, geo in series
    }
    cats = ["overall"] + [
        cat for cat in ("imaginary", "real", "shootout", "spectral")
        if any(isinstance(geos.get(cat), (int, float)) and geos.get(cat) > 0  # type: ignore[operator]
               for _, _, _, geos, _ in series)
    ]
    all_ratios = [
        float(v) for v in overall.values()
        if isinstance(v, (int, float)) and v > 0
    ]
    for _, _, _, geos, _ in series:
        for cat in cats[1:]:
            value = geos.get(cat)
            if isinstance(value, (int, float)) and value > 0:
                all_ratios.append(float(value))
    if not series or not all_ratios:
        return "<p class='legend'>No stratified nofib data.</p>"
    lo = math.floor(math.log10(min(all_ratios)))
    hi = math.ceil(math.log10(max(all_ratios)))
    if hi <= lo:
        hi = lo + 1
    margin = {"l": 110, "r": 90, "t": 30, "b": 30}
    plot_w = width - margin["l"] - margin["r"]
    row_h = max(40, 22 + 12 * len(series))
    height = margin["t"] + margin["b"] + row_h * len(cats)

    def x_of(ratio: float) -> float:
        return margin["l"] + (math.log10(ratio) - lo) / (hi - lo) * plot_w

    parts = [
        f'<svg viewBox="0 0 {width} {height}" role="img" '
        'aria-label="speed-stratified nofib geomeans, log axis">'
    ]
    for tick in LOG_TICKS_HTML:
        if not (10 ** lo <= tick <= 10 ** hi):
            continue
        x = x_of(tick)
        parts.append(
            f'<line x1="{x:.1f}" y1="{margin["t"] - 6}" x2="{x:.1f}" '
            f'y2="{height - margin["b"] + 6}" stroke="#e5e7eb"/>'
            f'<text x="{x:.1f}" y="{margin["t"] - 12}" text-anchor="middle" '
            f'font-size="11" fill="#4b5563">{fmt_ratio(tick)}</text>'
        )
    lane_h = (row_h - 20) / max(len(series), 1)
    for ci, cat in enumerate(cats):
        y0 = margin["t"] + ci * row_h
        parts.append(
            f'<text x="{margin["l"] - 8}" y="{y0 + row_h / 2:.1f}" '
            'text-anchor="end" font-size="12" '
            f'fill="#1f2937">{xml_escape(cat)}</text>'
        )
        for si, (label, color, opacity, geos, _) in enumerate(series):
            value = overall[label] if cat == "overall" else geos.get(cat)
            if not (isinstance(value, (int, float)) and value > 0):
                continue
            cy = y0 + 10 + (si + 0.5) * lane_h
            coverage = coverages.get(label)
            marker = _coverage_marker_attrs(color, coverage)
            warn = xml_escape(
                _partial_coverage_warning(coverage))
            parts.append(
                f'<circle cx="{x_of(float(value)):.1f}" cy="{cy:.1f}" '
                f'r="6" {marker} opacity="{opacity}">'
                f"<title>{xml_escape(label)} {xml_escape(cat)} geomean: "
                f"{fmt_ratio(float(value))}{warn}</title></circle>"
            )
            parts.append(
                f'<text x="{x_of(float(value)) + 9:.1f}" y="{cy + 4:.1f}" '
                f'font-size="11" fill="#374151">'
                f"{fmt_ratio(float(value))}</text>"
            )
    parts.append("</svg>")
    legend = (
        '<p class="legend">'
        + "".join(
            f'<span class="swatch" style="background:{color}"></span>'
            f"{xml_escape(label)}"
            for label, color, _, _, _ in series
        )
        + " · log10 axis; GraalVM translucent · "
        + xml_escape(_COVERAGE_LEGEND_NOTE)
        + "</p>"
    )
    return "".join(parts) + legend


#: Concentric spider rings (x native); the ``1x`` parity ring renders
#: highlighted, the rest as light grid rings.
_SPIDER_RINGS: tuple[float, ...] = (1.0, 2.0, 5.0, 10.0, 30.0)

#: Spider spokes: overall geomean plus the four NoFib categories.
_SPIDER_SPOKES: tuple[str, ...] = (
    "overall", "imaginary", "real", "shootout", "spectral",
)


def _spider_series(
    temurin: dict[str, dict], graal: dict[str, dict],
) -> list[tuple[str, str, bool, dict[str, float]]]:
    """``(label, color, dashed, {spoke: ratio})`` spider series.

    Only positive finite ratios are kept (INV-TEST-002: missing or
    non-positive cells never fabricate ``1.0x`` and never crash the
    log10 mapping). Series are ordered Temurin ``fast``/``norm``/``slow``
    first, then GraalVM in the same speed order.
    """
    series: list[tuple[str, str, bool, dict[str, float]]] = []
    for speed in ("fast", "norm", "slow"):
        for summaries, runtime, dashed in (
            (temurin, "Temurin", False),
            (graal, "GraalVM", True),
        ):
            summary = summaries.get(speed)
            if not isinstance(summary, dict):
                continue
            values: dict[str, float] = {}
            overall = summary.get("geomean_ratio")
            if (
                isinstance(overall, (int, float))
                and not isinstance(overall, bool)
                and math.isfinite(overall)
                and overall > 0
            ):
                values["overall"] = float(overall)
            cats = summary.get("category_geomeans")
            if isinstance(cats, dict):
                for spoke in _SPIDER_SPOKES[1:]:
                    value = cats.get(spoke)
                    if (
                        isinstance(value, (int, float))
                        and not isinstance(value, bool)
                        and math.isfinite(value)
                        and value > 0
                    ):
                        values[spoke] = float(value)
            if values:
                series.append((
                    f"{runtime} {speed}",
                    _STRAT_SPEED_COLORS[speed],
                    dashed,
                    values,
                ))
    return series


def svg_nofib_speed_spider(
    temurin: dict[str, dict], graal: dict[str, dict],
    width: int = 560, height: int = 470,
) -> str:
    """Log-scale Spider/Radar diagram of speed-stratified NoFib geomeans.

    Five radial spokes (``overall`` + the four NoFib categories) share a
    log10 radius; concentric rings mark ``1x`` (highlighted native
    parity), ``2x``, ``5x``, ``10x`` and ``30x``. Each present
    ``(runtime, speed)`` pair renders an overlaid polygon (Temurin solid,
    GraalVM dashed) with hover ``<title>`` tooltips carrying exact
    ratios. Series with fewer than three valid spokes render vertex dots
    only; missing/``None``/``NaN``/non-positive ratios are skipped, so
    the output never contains a ``NaN`` coordinate.
    """
    series = _spider_series(temurin, graal)
    if not series:
        return ""
    logs = [
        math.log10(ratio)
        for _, _, _, values in series
        for ratio in values.values()
    ]
    lo = math.floor(min(logs + [0.0]))
    if lo >= 0:
        lo = -1
    hi = max(max(logs), math.log10(_SPIDER_RINGS[-1]))
    if hi <= lo:
        hi = lo + 1
    hi = hi + 0.08 * (hi - lo)
    span = hi - lo

    cx = width / 2.0
    cy = height / 2.0 + 8.0
    radius = min(width, height) / 2.0 - 62.0

    def point(ratio: float, spoke_idx: int) -> tuple[float, float] | None:
        frac = (math.log10(ratio) - lo) / span
        angle = -math.pi / 2.0 + spoke_idx * 2.0 * math.pi / len(
            _SPIDER_SPOKES)
        r = max(0.0, min(1.0, frac)) * radius
        x = cx + r * math.cos(angle)
        y = cy + r * math.sin(angle)
        if not (
            math.isfinite(x) and math.isfinite(y) and math.isfinite(r)
        ):
            return None
        return (x, y)

    parts = [
        f'<svg viewBox="0 0 {width} {height}" role="img" '
        'aria-label="NoFib speed stratification spider, log10 radial">'
    ]
    for ring in _SPIDER_RINGS:
        ring_log = math.log10(ring)
        if not (lo - 1e-9 <= ring_log <= hi + 1e-9):
            continue
        r = max(0.0, min(1.0, (ring_log - lo) / span)) * radius
        if not math.isfinite(r) or r < 0.5:
            continue
        if ring == 1.0:
            parts.append(
                f'<circle cx="{cx:.1f}" cy="{cy:.1f}" r="{r:.1f}" '
                'fill="none" stroke="#0f766e" stroke-width="2" '
                'stroke-dasharray="7 4">'
                f"<title>1x native parity</title></circle>"
                f'<text x="{cx + 4:.1f}" y="{cy - r - 4:.1f}" '
                'font-size="11" font-weight="700" fill="#0f766e">'
                "1x</text>"
            )
        else:
            label = f"{ring:g}x"
            parts.append(
                f'<circle cx="{cx:.1f}" cy="{cy:.1f}" r="{r:.1f}" '
                'fill="none" stroke="#d1d5db" stroke-width="1">'
                f"<title>{label} vs native</title></circle>"
                f'<text x="{cx + 4:.1f}" y="{cy - r - 4:.1f}" '
                'font-size="10" fill="#6b7280">'
                f"{label}</text>"
            )
    for idx, spoke in enumerate(_SPIDER_SPOKES):
        angle = -math.pi / 2.0 + idx * 2.0 * math.pi / len(_SPIDER_SPOKES)
        ex = cx + radius * math.cos(angle)
        ey = cy + radius * math.sin(angle)
        lx = cx + (radius + 16.0) * math.cos(angle)
        ly = cy + (radius + 16.0) * math.sin(angle)
        if not all(
            math.isfinite(v) for v in (ex, ey, lx, ly)
        ):
            continue
        anchor = (
            "middle"
            if abs(math.cos(angle)) < 0.35
            else ("start" if math.cos(angle) > 0 else "end")
        )
        parts.append(
            f'<line x1="{cx:.1f}" y1="{cy:.1f}" x2="{ex:.1f}" y2="{ey:.1f}" '
            'stroke="#9ca3af" stroke-width="1"/>'
            f'<text x="{lx:.1f}" y="{ly + 4:.1f}" text-anchor="{anchor}" '
            f'font-size="12" fill="#1f2937">{xml_escape(spoke)}</text>'
        )
    for label, color, dashed, values in series:
        pts: list[str] = []
        dots: list[str] = []
        for idx, spoke in enumerate(_SPIDER_SPOKES):
            ratio = values.get(spoke)
            if ratio is None:
                continue
            xy = point(ratio, idx)
            if xy is None:
                continue
            pts.append(f"{xy[0]:.1f},{xy[1]:.1f}")
            dots.append(
                f'<circle cx="{xy[0]:.1f}" cy="{xy[1]:.1f}" r="3.5" '
                f'fill="{color}">'
                f"<title>{xml_escape(label)} {xml_escape(spoke)}: "
                f"{fmt_ratio(ratio)}</title></circle>"
            )
        if len(pts) >= 3:
            dash = ' stroke-dasharray="7 4"' if dashed else ""
            fill_opacity = "0.05" if dashed else "0.09"
            tip = " · ".join(
                f"{spoke} {fmt_ratio(values[spoke])}"
                for spoke in _SPIDER_SPOKES
                if spoke in values
            )
            parts.append(
                f'<polygon points="{" ".join(pts)}" fill="{color}" '
                f'fill-opacity="{fill_opacity}" stroke="{color}" '
                f'stroke-width="2"{dash}>'
                f"<title>{xml_escape(label)}: {xml_escape(tip)}</title>"
                "</polygon>"
            )
        parts.extend(dots)
    parts.append("</svg>")
    legend = (
        '<p class="legend">'
        + "".join(
            f'<span class="swatch" style="'
            + (
                f"border:2px dashed {color};background:#fff"
                if dashed
                else f"background:{color}"
            )
            + f'"></span>{xml_escape(label)}'
            for label, color, dashed, _ in series
        )
        + " · log10 radial spokes (overall + 4 NoFib categories); "
        "rings 1x (parity, highlighted), 2x, 5x, 10x, 30x; "
        "Temurin solid, GraalVM dashed · hover any vertex for exact ratios</p>"
    )
    return "".join(parts) + legend


def _strat_slot_fallback(
    snapshots: list[dict], latest_idx: int, slot: str,
) -> tuple[float | None, str | None]:
    """``(geomean, source snapshot id)`` for a missing stratified slot."""
    value, source_id, is_current = nofib_speed_slot_value(
        snapshots, latest_idx, slot)
    if value is None or is_current:
        return None, None
    return value, source_id


# Display runtime name -> NoFib slot family key.
_STRAT_RUNTIME_FAMILY: dict[str, str] = {
    "Temurin": "temurin",
    "GraalVM": "graal",
}


def _strat_pills_html(
    snapshots: list[dict],
    temurin: dict[str, dict], graal: dict[str, dict],
) -> str:
    """KPI pills with per-speed geomeans (fallback when not yet ingested).

    Every ``(runtime, speed)`` pair renders a pill: the latest snapshot's
    geomean when present, else ``last: <val> @ <wave>`` from the newest
    earlier snapshot, else an explicit never-run pill.
    """
    latest_idx = len(snapshots) - 1 if snapshots else 0
    pills = []
    for speed in ("fast", "norm", "slow"):
        for runtime, summaries in (("Temurin", temurin), ("GraalVM", graal)):
            summary = summaries.get(speed)
            coverage: tuple[int, int] | None = None
            if summary is not None:
                text = (f"{runtime} {speed}: "
                        f"{fmt_ratio(summary.get('geomean_ratio'))}")
                coverage = _nofib_summary_coverage(summary)
            else:
                slot = _NOFIB_SPEED_SLOTS.get(
                    (_STRAT_RUNTIME_FAMILY[runtime], speed), "")
                value, source_id = _strat_slot_fallback(
                    snapshots, latest_idx, slot)
                if value is None:
                    text = f"{runtime} {speed}: — (never run)"
                else:
                    short = short_wave_label(str(source_id))
                    text = (f"{runtime} {speed}: last "
                            f"{fmt_ratio(value)} @ {short}")
                    coverage = _nofib_slot_coverage_by_source(
                        snapshots, source_id, slot)
            partial = _is_partial_coverage(coverage)
            if partial:
                assert coverage is not None
                text += (f" ({coverage[0]}/{coverage[1]}"
                         f"{_PARTIAL_PILL_SUFFIX})")
            if partial:
                style = ('display:inline-block;padding:2px 10px;'
                         'border-radius:9999px;background:#fffbeb;'
                         'border:1px solid #f59e0b;color:#92400e;'
                         'font-weight:600;font-size:0.82rem;')
            else:
                style = ('display:inline-block;padding:2px 10px;'
                         'border-radius:9999px;background:#f3f4f6;'
                         'border:1px solid #e5e7eb;font-weight:600;'
                         'font-size:0.82rem;')
            pills.append(
                f'<span style="{style}'
                f'margin:2px 4px 2px 0">{xml_escape(text)}</span>'
            )
    if not pills:
        return ""
    return "<p>" + "".join(pills) + "</p>"


def _strat_summary_rows_html(
    snapshots: list[dict],
    temurin: dict[str, dict], graal: dict[str, dict],
) -> str:
    """HTML rows for the speed-stratified summary table.

    All six ``(runtime, speed)`` rows always render: the latest snapshot's
    summary when present, else a ``last:`` fallback row pointing at the
    newest earlier snapshot (or an explicit never-run row).
    """
    latest_idx = len(snapshots) - 1 if snapshots else 0
    rows = []
    for speed in ("fast", "norm", "slow"):
        for runtime, summaries in (("Temurin", temurin), ("GraalVM", graal)):
            summary = summaries.get(speed)
            if summary is not None:
                cats = summary.get("category_geomeans") or {}
                p10 = summary.get("p10_ratio")
                p50 = summary.get("p50_ratio")
                p90 = summary.get("p90_ratio")
                geo_suffix = xml_escape(_coverage_suffix_md(
                    _nofib_summary_coverage(summary)))
                rows.append(
                    "<tr>"
                    f"<td><code>{xml_escape(speed)}</code></td>"
                    f"<td>{xml_escape(runtime)}</td>"
                    f"<td class='num'>{summary.get('passed')}/"
                    f"{summary.get('total')}</td>"
                    f"<td class='num'>{fmt_ratio(summary.get('geomean_ratio'))}"
                    f"{geo_suffix}</td>"
                    f"<td class='num'>{fmt_log10(summary.get('log10_geomean_ratio'))}</td>"
                    f"<td class='num'>{fmt_ratio(p10)} / {fmt_ratio(p50)} / "
                    f"{fmt_ratio(p90)}</td>"
                    + "".join(
                        f"<td class='num'>{fmt_ratio(cats.get(cat))}</td>"
                        for cat in ("imaginary", "real", "shootout", "spectral")
                    )
                    + "</tr>"
                )
                continue
            slot = _NOFIB_SPEED_SLOTS.get(
                (_STRAT_RUNTIME_FAMILY[runtime], speed), "")
            value, source_id = _strat_slot_fallback(
                snapshots, latest_idx, slot)
            if value is None:
                geo_cell = "— (never run)"
            else:
                short = short_wave_label(str(source_id))
                fallback_cov = _nofib_slot_coverage_by_source(
                    snapshots, source_id, slot)
                suffix = xml_escape(_coverage_suffix_md(fallback_cov))
                geo_cell = (f"last: {fmt_ratio(value)} @ "
                            f"<code>{xml_escape(short)}</code>{suffix}")
            rows.append(
                "<tr>"
                f"<td><code>{xml_escape(speed)}</code></td>"
                f"<td>{xml_escape(runtime)}</td>"
                "<td class='num'>—</td>"
                f"<td class='num'>{geo_cell}</td>"
                "<td class='num'>—</td>"
                "<td class='num'>—</td>"
                "<td class='num'>—</td>"
                "<td class='num'>—</td>"
                "<td class='num'>—</td>"
                "<td class='num'>—</td>"
                "</tr>"
            )
    return "".join(rows)


def _strat_scaling_row_html(
    row: dict, summaries_by_speed: dict[str, dict] | None = None,
) -> str:
    """One scaling-table HTML row with color-coded badges.

    A benchmark absent at a speed renders an honest missing-cell badge
    (:func:`_strat_missing_reason` with a hover ``title``) instead of an
    opaque ``—`` dash.
    """
    amp = row["amplification"]
    marginal = row["marginal_ratio"]
    nat_scale = row["native_scale"]
    jvm_scale = row["jvm_scale"]

    def ratio_cell(speed: str, cell: dict | None) -> str:
        if not isinstance(cell, dict):
            label, tooltip = _strat_missing_reason(
                str(row["benchmark"]), speed, summaries_by_speed)
            return (
                "<td class='num'>"
                f"{_strat_missing_badge_html(label, tooltip)}</td>"
            )
        ratio = cell.get("ratio")
        txt = fmt_ratio(ratio) if isinstance(
            ratio, (int, float)) else "—"
        native = cell.get("native_ms")
        jvm = cell.get("jvm_ms")
        if (
            isinstance(native, (int, float))
            and isinstance(jvm, (int, float))
        ):
            return (
                f"<td class='num' title='nat {native:.0f}ms, jvm {jvm:.0f}ms'>"
                f"{txt}</td>"
            )
        return f"<td class='num'>{txt}</td>"

    if isinstance(marginal, (int, float)):
        if marginal <= 1.0:
            badge = (
                '<span style="background:#dcfce7;color:#166534;'
                "padding:1px 8px;border-radius:9999px;font-weight:600\">"
                f"{marginal:.2f}x</span>"
            )
        else:
            badge = f"{marginal:.2f}x"
        marginal_html = f"<td class='num'>{badge}</td>"
    else:
        marginal_html = "<td class='num'>—</td>"
    if isinstance(amp, (int, float)):
        if amp >= 1.5:
            badge = (
                '<span style="background:#fef3c7;color:#92400e;'
                "padding:1px 8px;border-radius:9999px;font-weight:600\">"
                f"{amp:.2f}x</span>"
            )
        else:
            badge = f"{amp:.2f}x"
        amp_html = f"<td class='num'>{badge}</td>"
    else:
        amp_html = "<td class='num'>—</td>"
    nat_txt = f"{nat_scale:.2f}x" if isinstance(
        nat_scale, (int, float)) else "—"
    jvm_txt = f"{jvm_scale:.2f}x" if isinstance(
        jvm_scale, (int, float)) else "—"
    return (
        f"<tr><td>{xml_escape(row['benchmark'])}</td>"
        f"{ratio_cell('fast', row['fast'])}"
        f"{ratio_cell('norm', row['norm'])}"
        f"{ratio_cell('slow', row['slow'])}"
        f"<td class='num'>{nat_txt}</td>"
        f"<td class='num'>{jvm_txt}</td>"
        f"{amp_html}"
        f"{marginal_html}</tr>"
    )


def render_nofib_stratified_html(snapshots: list[dict]) -> str:
    """``NoFib Speed Stratification`` HTML card (``""`` when fast-only)."""
    strat_snaps = _stratified_snapshots(snapshots)
    if not strat_snaps:
        return ""
    latest = snapshots[-1]
    temurin, graal = _snapshot_stratified_summaries(latest)
    parts = [
        "<h2>4b · NoFib speed stratification (fast / norm / slow)</h2>",
        "<p>Temurin and GraalVM NoFib geomeans stratified by input-size "
        "speed. <code>fast</code> is the canonical longitudinal slot; "
        "<code>norm</code> / <code>slow</code> grow input sizes to cancel "
        "cold-start effects (marginal <code>ΔJVM/ΔNat</code>) and expose "
        "superlinear RTS/GC scaling. Rows missing on the latest snapshot "
        "show the latest earlier value (<code>last:</code>) or an explicit "
        "never-run note. "
        f"Denominator: {xml_escape(NOFIB_DENOMINATOR_NOTE)}.</p>",
        _strat_pills_html(snapshots, temurin, graal),
        svg_nofib_stratified(temurin, graal),
        svg_nofib_speed_spider(temurin, graal),
        "<table><tr><th>Speed</th><th>Runtime</th><th>Passed/Total</th>"
        "<th>Geomean</th><th>log10</th><th>p10 / p50 / p90</th>"
        "<th>imaginary</th><th>real</th><th>shootout</th>"
        f"<th>spectral</th></tr>"
        f"{_strat_summary_rows_html(snapshots, temurin, graal)}"
        "</table>",
    ]
    speeds_present = [s for s in ("fast", "norm", "slow") if s in temurin]
    if len(speeds_present) >= 2:
        rows = _stratified_scaling_rows(
            temurin.get("fast", {}).get("benchmarks") or {},
            temurin.get("norm", {}).get("benchmarks") or {},
            temurin.get("slow", {}).get("benchmarks") or {},
        )
        sub_native = [
            r for r in rows
            if r["marginal_ratio"] is not None
            and r["marginal_ratio"] <= 1.0
        ]
        superlinear = [
            r for r in rows
            if r["amplification"] is not None
            and r["amplification"] >= 1.5
        ]

        def scaling_table(title: str, table_rows: list[dict],
                          open: bool = False) -> str:
            body = "".join(
                _strat_scaling_row_html(r, temurin) for r in table_rows
            )
            tag = '<details class="fold-section" open>' if open else \
                '<details class="fold-section">'
            return (
                f"{tag}<summary>{xml_escape(title)} "
                f"({len(table_rows)})</summary>"
                f"<p class='legend'>{xml_escape(_STRAT_MISSING_CELLS_LEGEND_MD)}</p>"
                "<table><tr><th>Benchmark</th><th>R_fast</th><th>R_norm</th>"
                "<th>R_slow</th><th>Nat Scale</th><th>JVM Scale</th>"
                "<th>Amp</th><th>Marginal ΔJVM/ΔNat</th></tr>"
                f"{body}</table></details>"
            )

        parts.append(
            scaling_table("All paired multi-speed benchmarks", rows,
                          open=True)
        )
        parts.append(
            scaling_table(
                "Sub-native ΔJVM/ΔNat ≤ 1.0x (JVM beats or matches native "
                "once cold startup cancels)",
                sub_native,
            )
        )
        parts.append(
            scaling_table("Superlinear Amp ≥ 1.5x (RTS/GC/heap bottlenecks "
                          "masked at fast)",
                          superlinear)
        )
    return "\n".join(p for p in parts if p)


def _ab_entry_crashed_cells(entry: dict) -> list[str]:
    """Sorted union of crashed/dropped cells across an A/B entry.

    Combines the entry-level ``crashed_or_dropped_cells`` (written by
    ``--ingest-ab``) with every metric's own list, so hand-built entries
    and older ledgers without the top-level key still badge correctly.
    """
    crashed: set[str] = set()
    top = entry.get("crashed_or_dropped_cells")
    if isinstance(top, list):
        crashed.update(str(c) for c in top)
    for key in _AB_WARM_KEYS + _AB_NOFIB_KEYS:
        metric = entry.get(key)
        if not isinstance(metric, dict):
            continue
        cells = metric.get("crashed_or_dropped_cells")
        if isinstance(cells, list):
            crashed.update(str(c) for c in cells)
    return sorted(crashed)


def _ab_crash_badge_md(cells: list[str]) -> str:
    """``**CRASHED / INVALID (`a`, `b`)**`` (empty when no crashes)."""
    if not cells:
        return ""
    names = ", ".join(f"`{c}`" for c in cells)
    return f"**CRASHED / INVALID ({names})**"


def _ab_drift_badge_md(cells: list[str]) -> str:
    """``[!] native drift >2% (`a`)`` (empty when no drifted cells)."""
    if not cells:
        return ""
    names = ", ".join(f"`{c}`" for c in cells)
    return f"[!] native drift >2% ({names})"


def _ab_metric_cell_text(metric: object) -> str:
    """Markdown ``Base -> Exp, Δ%`` cell text (``n/a`` when absent).

    Entries with direct ``jvm_ms`` data render the paired JVM-wall delta
    alongside the ratio delta; ``>2%`` native drift, shared-native arms,
    and crashed cells badge inline.
    """
    if not isinstance(metric, dict):
        return "n/a"
    base = metric.get("base_geomean")
    exp = metric.get("exp_geomean")
    pct = metric.get("pct_change")
    if not (
        isinstance(base, (int, float))
        and isinstance(exp, (int, float))
        and isinstance(pct, (int, float))
        and math.isfinite(base)
        and math.isfinite(exp)
        and math.isfinite(pct)
    ):
        return "n/a"
    # Legacy ledgers without direct ``jvm_ms`` data render byte-identical
    # ``(-10.0%)`` text; entries carrying a JVM-wall delta extend the
    # parenthetical to ``(-10.0% ratio, -9.5% JVM)``.
    text = f"{fmt_ratio(base)} → {fmt_ratio(exp)} ({pct:+.1f}%"
    jvm_pct = metric.get("jvm_ms_delta_pct")
    if (
        isinstance(jvm_pct, (int, float))
        and not isinstance(jvm_pct, bool)
        and math.isfinite(jvm_pct)
    ):
        text += f" ratio, {jvm_pct:+.1f}% JVM"
    text += ")"
    if metric.get("shared_native") is True:
        text += " · shared native"
    drift = metric.get("native_drift_cells")
    if isinstance(drift, list) and drift:
        text += f" · {_ab_drift_badge_md([str(c) for c in drift])}"
    crashed = metric.get("crashed_or_dropped_cells")
    if (isinstance(crashed, list) and crashed) or metric.get("has_crashes"):
        text += " · **CRASHED / INVALID**"
    return text


def _ab_verdict_markdown(verdict: str) -> str:
    return f"**{str(verdict).upper()}**"


def _ab_key_deltas_markdown(entry: dict) -> str:
    """Winner/loser delta summary for the Markdown notes column."""
    deltas = ab_key_deltas(entry)
    if deltas is None:
        return ""
    (winner, winner_pct), (loser, loser_pct) = deltas
    return f"`{winner}` {winner_pct:+.1f}% · `{loser}` {loser_pct:+.1f}%"


def render_ab_markdown(experiments: list[dict]) -> str:
    """``## Isolated & Feature-Toggle A/B Experiments`` Markdown section."""
    if not experiments:
        return ""
    lines = [
        "## Isolated & Feature-Toggle A/B Experiments",
        "",
        "_Standalone paired A/B runs (baseline flags off vs a single "
        "feature toggle on). `Δ% = (Exp/Base − 1) × 100%`, so negative % is "
        "a speedup (lower JVM/Native ratio). Ratio Δ% compares JVM/Native "
        "ratios; JVM Δ% compares direct JVM wall times. `CRASHED / INVALID` "
        "flags cells the experiment arm unilaterally dropped; "
        "`[!] native drift >2%` flags native-denominator drift._",
        "",
        "| ID | Experiment | Commit | Temurin Warm (Base -> Exp, Δ%) | "
        "GraalVM Warm (Base -> Exp, Δ%) | Temurin NoFib (Base -> Exp, Δ%) | "
        "GraalVM NoFib (Base -> Exp, Δ%) | Verdict | Reconsider when | "
        "Key Cell Deltas / Notes |",
        "| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |",
    ]
    for entry in experiments:
        notes = str(entry.get("notes", "")).replace("\n", " ")
        reconsider = ab_reconsider_when(entry).replace("\n", " ")
        key_deltas = _ab_key_deltas_markdown(entry)
        notes_cell = f"{key_deltas}; {notes}" if key_deltas and notes else (
            key_deltas or notes or "n/a"
        )
        crash_badge = _ab_crash_badge_md(_ab_entry_crashed_cells(entry))
        if crash_badge:
            notes_cell = f"{crash_badge}; {notes_cell}"
        lines.append(
            f"| `{entry.get('id')}` | {entry.get('label')} | "
            f"`{entry.get('commit')}` | "
            f"{_ab_metric_cell_text(entry.get('temurin_warm'))} | "
            f"{_ab_metric_cell_text(entry.get('graal_warm'))} | "
            f"{_ab_metric_cell_text(entry.get('temurin_nofib'))} | "
            f"{_ab_metric_cell_text(entry.get('graal_nofib'))} | "
            f"{_ab_verdict_markdown(str(entry.get('verdict', '')))} | "
            f"{reconsider} | "
            f"{notes_cell} |"
        )
    lines.append("")
    return "\n".join(lines)


_AB_BADGE_STYLE: dict[str, str] = {
    "promote": "background:#dcfce7;color:#166534",
    "opt-in": "background:#fef3c7;color:#92400e",
    "reject": "background:#fee2e2;color:#991b1b",
    "pending": "background:#e0e7ff;color:#3730a3",
}


def _ab_verdict_badge_html(verdict: str) -> str:
    style = _AB_BADGE_STYLE.get(
        verdict, "background:#f3f4f6;color:#374151")
    return (
        f'<span style="{style};padding:2px 8px;border-radius:9999px;'
        f'font-weight:600;font-size:0.78rem;white-space:nowrap">'
        f"{xml_escape(verdict.upper())}</span>"
    )


def _ab_crash_badge_html(cells: list[str]) -> str:
    """``<strong>CRASHED / INVALID (<code>a</code>, ...)</strong>``."""
    if not cells:
        return ""
    names = ", ".join(f"<code>{xml_escape(c)}</code>" for c in cells)
    return f"<strong>CRASHED / INVALID ({names})</strong>"


def _ab_drift_badge_html(cells: list[str]) -> str:
    """Compact hover-box badge listing >2% native-drifted cells on hover."""
    if not cells:
        return ""
    noun = "cell" if len(cells) == 1 else "cells"
    plain_list = ", ".join(cells)
    code_list = ", ".join(f"<code>{xml_escape(c)}</code>" for c in cells)
    return (
        f'<span class="ab-drift-badge" tabindex="0" '
        f'title="Drifted cells (&gt;2%): {xml_escape(plain_list)}">'
        f"<strong>native drift &gt;2%</strong> ({len(cells)} {noun})"
        f'<span class="ab-drift-popover"><strong>Drifted (&gt;2%):</strong> '
        f"{code_list}</span></span>"
    )


def _ab_metric_cell_html(metric: object) -> str:
    """HTML ``Base -> Exp (Δ%)`` cell with a color-coded delta.

    Entries with direct ``jvm_ms`` data append the JVM-wall delta;
    ``>2%`` native drift, shared-native arms, and crashed cells badge
    inline. Metrics without the new keys render exactly as before.
    """
    if not isinstance(metric, dict):
        return "n/a"
    base = metric.get("base_geomean")
    exp = metric.get("exp_geomean")
    pct = metric.get("pct_change")
    if not (
        isinstance(base, (int, float))
        and isinstance(exp, (int, float))
        and isinstance(pct, (int, float))
        and math.isfinite(base)
        and math.isfinite(exp)
        and math.isfinite(pct)
        and not isinstance(base, bool)
        and not isinstance(exp, bool)
        and not isinstance(pct, bool)
    ):
        return "n/a"
    color = "#16a34a" if pct < 0 else ("#b91c1c" if pct > 5 else "#d97706")
    jvm_pct = metric.get("jvm_ms_delta_pct")
    if (
        isinstance(jvm_pct, (int, float))
        and not isinstance(jvm_pct, bool)
        and math.isfinite(jvm_pct)
    ):
        jvm_color = (
            "#16a34a" if jvm_pct < 0
            else ("#b91c1c" if jvm_pct > 5 else "#d97706")
        )
        delta = (
            f"<span style=\"color:{color};font-weight:600\">{pct:+.1f}%"
            f"</span> ratio, "
            f"<span style=\"color:{jvm_color};font-weight:600\">"
            f"{jvm_pct:+.1f}%</span> JVM"
        )
    else:
        delta = (
            f"<span style=\"color:{color};font-weight:600\">{pct:+.1f}%</span>"
        )
    text = f"{fmt_ratio(base)} → {fmt_ratio(exp)} ({delta})"
    if metric.get("shared_native") is True:
        text += " · shared native"
    drift = metric.get("native_drift_cells")
    if isinstance(drift, list) and drift:
        text += (
            " · " + _ab_drift_badge_html([str(c) for c in drift])
        )
    crashed = metric.get("crashed_or_dropped_cells")
    if (isinstance(crashed, list) and crashed) or metric.get("has_crashes"):
        text += " · <strong>CRASHED / INVALID</strong>"
    return text


def _ab_key_deltas_html(entry: dict) -> str:
    """Winner/loser delta summary as HTML with ``<code>`` names."""
    deltas = ab_key_deltas(entry)
    if deltas is None:
        return ""
    (winner, winner_pct), (loser, loser_pct) = deltas
    wcolor = "#16a34a" if winner_pct < 0 else "#d97706"
    lcolor = "#16a34a" if loser_pct < 0 else (
        "#b91c1c" if loser_pct > 5 else "#d97706")
    return (
        f"<code>{xml_escape(winner)}</code> "
        f"<span style=\"color:{wcolor};font-weight:600\">"
        f"{winner_pct:+.1f}%</span> · <code>{xml_escape(loser)}</code> "
        f"<span style=\"color:{lcolor};font-weight:600\">"
        f"{loser_pct:+.1f}%</span>"
    )


def svg_ab_diverging(experiments: list[dict], width: int = 880) -> str:
    """Compact horizontal diverging ``% change`` chart for A/B experiments.

    One lane per experiment for Temurin Warm and Temurin NoFib: negative
    % (speedup) bars extend left of the ``0%`` center in green, positive
    % (slowdown) bars extend right in amber (<=+5%) or red (>+5%).
    """
    lanes: list[tuple[str, str, float]] = []
    for entry in experiments:
        exp_id = str(entry.get("id", ""))
        for key, lane_label in (
            ("temurin_warm", "Temurin Warm"),
            ("temurin_nofib", "Temurin NoFib"),
        ):
            metric = entry.get(key)
            pct = metric.get("pct_change") if isinstance(metric, dict) else None
            if (
                isinstance(pct, (int, float))
                and not isinstance(pct, bool)
                and math.isfinite(pct)
            ):
                lanes.append((exp_id, lane_label, float(pct)))
    if not lanes:
        return "<p class='legend'>No A/B delta data.</p>"
    max_abs = max(5.0, max(abs(pct) for _, _, pct in lanes))
    margin = {"l": 250, "r": 110, "t": 30, "b": 34}
    plot_w = width - margin["l"] - margin["r"]
    row_h = 26
    height = margin["t"] + margin["b"] + row_h * len(lanes)
    center = margin["l"] + plot_w / 2

    def x_of(pct: float) -> float:
        return center + (pct / max_abs) * (plot_w / 2)

    parts = [
        f'<svg viewBox="0 0 {width} {height}" role="img" '
        'aria-label="A/B percent change diverging chart, 0% center">'
    ]
    for tick in (-max_abs, -max_abs / 2, 0.0, max_abs / 2, max_abs):
        x = x_of(tick)
        dashed = ' stroke-dasharray="3,3" stroke="#9ca3af"' if tick == 0.0 else (
            ' stroke="#e5e7eb"')
        parts.append(
            f'<line x1="{x:.1f}" y1="{margin["t"] - 6}" x2="{x:.1f}" '
            f'y2="{height - margin["b"] + 6}"{dashed}/>'
            f'<text x="{x:.1f}" y="{margin["t"] - 12}" text-anchor="middle" '
            f'font-size="11" fill="#4b5563">{tick:+.1f}%</text>'
        )
    parts.append(
        f'<text x="{margin["l"]}" y="{height - 8}" font-size="11" '
        f'fill="#4b5563">negative % (left of 0%) is a speedup \u00b7 '
        f"positive % (right) is a slowdown</text>"
    )
    for i, (exp_id, lane_label, pct) in enumerate(lanes):
        y = margin["t"] + i * row_h + row_h / 2
        label = exp_id if len(exp_id) <= 32 else exp_id[:31] + "…"
        parts.append(
            f'<text x="{margin["l"] - 8}" y="{y + 4:.1f}" text-anchor="end" '
            f'font-size="11" fill="#1f2937">{xml_escape(label)} '
            f'<tspan fill="#6b7280">{xml_escape(lane_label)}</tspan></text>'
        )
        x = x_of(pct)
        color = (
            "#16a34a" if pct < 0
            else ("#b91c1c" if pct > 5 else "#d97706")
        )
        bar_x = min(center, x)
        bar_w = max(abs(x - center), 2.0 if pct == 0 else abs(x - center))
        parts.append(
            f'<rect x="{bar_x:.1f}" y="{y - 7:.1f}" width="{bar_w:.1f}" '
            f'height="14" rx="3" fill="{color}" opacity="0.85">'
            f"<title>{xml_escape(exp_id)} {xml_escape(lane_label)}: "
            f"{pct:+.1f}%</title></rect>"
        )
        anchor = "start" if pct >= 0 else "end"
        lx = x + (6 if pct >= 0 else -6)
        parts.append(
            f'<text x="{lx:.1f}" y="{y + 4:.1f}" text-anchor="{anchor}" '
            f'font-size="10" fill="{color}">{pct:+.1f}%</text>'
        )
    parts.append("</svg>")
    return "".join(parts)


def render_ab_html(experiments: list[dict]) -> str:
    """Styled HTML A/B section: diverging chart + verdict-badge table."""
    if not experiments:
        return ""
    rows = []
    for entry in experiments:
        verdict = str(entry.get("verdict", ""))
        reconsider_html = format_inline_html(ab_reconsider_when(entry))
        notes_html = format_inline_html(str(entry.get("notes", "")))
        key_deltas = _ab_key_deltas_html(entry)
        notes_cell = (
            f"{key_deltas}<br>{notes_html}"
            if key_deltas and notes_html
            else (key_deltas or notes_html or "n/a")
        )
        crash_badge = _ab_crash_badge_html(_ab_entry_crashed_cells(entry))
        if crash_badge:
            notes_cell = f"{crash_badge}<br>{notes_cell}"
        exp_id = xml_escape(str(entry.get("id", "")))
        rows.append(
            f"<tbody class='ab-entry' data-ab-id='{exp_id}'>"
            "<tr class='ab-row-head'>"
            f"<td class='ab-exp' colspan='2' title='ID: {exp_id}'>"
            f"<span class='ab-title' title='ID: {exp_id}'>"
            f"{format_inline_html(str(entry.get('label', '')))}</span></td>"
            f"<td class='col-center ab-commit'><code>{xml_escape(str(entry.get('commit')))}</code></td>"
            f"<td class='col-center ab-verdict'>{_ab_verdict_badge_html(verdict)}</td>"
            "</tr>"
            "<tr class='ab-row-metrics'>"
            f"<td class='num ab-metric'><span class='ab-field-label'>Temurin Warm</span>{_ab_metric_cell_html(entry.get('temurin_warm'))}</td>"
            f"<td class='num ab-metric'><span class='ab-field-label'>GraalVM Warm</span>{_ab_metric_cell_html(entry.get('graal_warm'))}</td>"
            f"<td class='num ab-metric'><span class='ab-field-label'>Temurin NoFib</span>{_ab_metric_cell_html(entry.get('temurin_nofib'))}</td>"
            f"<td class='num ab-metric'><span class='ab-field-label'>GraalVM NoFib</span>{_ab_metric_cell_html(entry.get('graal_nofib'))}</td>"
            "</tr>"
            "<tr class='ab-row-reconsider'>"
            f"<td class='ab-reconsider' colspan='4'><span class='ab-inline-label'>Reconsider when</span>{reconsider_html}</td>"
            "</tr>"
            "<tr class='ab-row-notes'>"
            f"<td class='ab-notes' colspan='4'><span class='ab-inline-label'>Notes</span>{notes_cell}</td>"
            "</tr>"
            "</tbody>"
        )
    return (
        "<h2>Isolated &amp; Feature-Toggle A/B Experiments</h2>"
        "<p>Standalone paired A/B runs (baseline flags off vs a single "
        "feature toggle on). <code>Δ% = (Exp/Base − 1) × 100%</code>, so "
        "negative % is a speedup (lower JVM/Native ratio). Ratio Δ% compares "
        "JVM/Native ratios; JVM Δ% compares direct JVM wall times. "
        "<strong>CRASHED / INVALID</strong> flags cells the experiment arm "
        "unilaterally dropped; "
        "<strong>native drift &gt;2%</strong> flags native-denominator "
        "drift (hover for drifted cells). Hover an experiment title for its "
        "ID, or any bar for the exact delta.</p>"
        f"{svg_ab_diverging(experiments)}"
        '<p class="legend">'
        '<span class="swatch" style="background:#16a34a"></span>speedup '
        "(negative %)"
        '<span class="swatch" style="background:#d97706"></span>'
        "slowdown ≤ +5%"
        '<span class="swatch" style="background:#b91c1c"></span>'
        "slowdown &gt; +5%</p>"
        '<div class="ab-table-wrap"><table class="ab-table">'
        '<colgroup><col class="ab-col-slot"><col class="ab-col-slot">'
        '<col class="ab-col-slot"><col class="ab-col-slot"></colgroup>'
        "<thead><tr>"
        "<th class='col-left' colspan='2'>Experiment</th>"
        "<th class='col-center'>Commit</th>"
        "<th class='col-center'>Verdict</th>"
        "</tr></thead>"
        f"{''.join(rows)}</table></div>"
    )


# --------------------------------------------------------------------------
# Multi-backend rendering (Temurin/GraalVM JVM, CoreCLR, LLVM Phase B)
# --------------------------------------------------------------------------

# Trend series drawn on the multi-backend chart: (snapshot summary key,
# backend id, human label). Cold series render dashed. Temurin warm reuses
# the historical warm-jit color so the chart stays comparable.
_MULTIBACKEND_TREND_SERIES: tuple[tuple[str, str, str, bool], ...] = (
    ("suite_warm", "temurin", "Temurin 25 warm", False),
    ("suite_cold", "temurin", "Temurin 25 cold", True),
    ("graalvm_warm", "graalvm", "GraalVM 25 warm", False),
    ("graalvm_cold", "graalvm", "GraalVM 25 cold", True),
    ("clr_net10_warm", "clr_net10", "CoreCLR 10 warm", False),
    ("clr_net10_cold", "clr_net10", "CoreCLR 10 cold", True),
    ("clr_r2r_cold", "clr_r2r", "CoreCLR 10 R2R cold", True),
    ("clr_nativeaot_warm", "clr_nativeaot", "NativeAOT warm", False),
    ("clr_nativeaot_cold", "clr_nativeaot", "NativeAOT cold", True),
    ("llvm_phaseb_warm", "llvm_phaseb", "LLVM Phase B warm", False),
    ("llvm_phaseb_cold", "llvm_phaseb", "LLVM Phase B cold", True),
    ("wasmgc_wasmtime47_warm", "wasmgc_wasmtime47", "Wasmtime 47 warm", False),
    ("wasmgc_wasmtime47_cold", "wasmgc_wasmtime47", "Wasmtime 47 cold", True),
)


def _trend_series_backend(summary_key: str) -> str | None:
    """Non-JVM backend owning a trend series key, else None."""
    for backend in NON_JVM_PROVENANCE_BACKENDS:
        if summary_key in (f"{backend}_warm", f"{backend}_cold"):
            return backend
    return None


def _multibackend_series_value(snapshot: dict, summary_key: str) -> float | None:
    """Warm/cold geomean for a trend series key (None when unresolved).

    Non-JVM series resolve only with canonical ``accept`` provenance
    (INV-TEST-004): unprovenanced synthetic geomeans never reach trend
    lines, tooltips, or legend swatches.
    """
    backend = _trend_series_backend(summary_key)
    if (backend is not None and isinstance(snapshot, dict)
            and not backend_has_canonical_accept(snapshot, backend)):
        return None
    if summary_key == "suite_warm":
        value = (snapshot.get("suite_summary") or {}).get("geomean_warm_ratio")
    elif summary_key == "suite_cold":
        value = (snapshot.get("suite_summary") or {}).get("geomean_cold_ratio")
    else:
        summary = snapshot.get(summary_key)
        value = (summary or {}).get("geomean_ratio") if isinstance(
            summary, dict) else None
    if (isinstance(value, (int, float)) and not isinstance(value, bool)
            and math.isfinite(value) and value > 0):
        return float(value)
    return None


def _cells_tooltip_noun(cells_txt: str) -> str:
    """``""`` after warm-eligible counts, ``" benchmarks"`` otherwise."""
    if "warm-eligible" in cells_txt:
        return ""
    return " benchmarks"


def _warm_eligible_cells_text(resolved: int, total: int,
                              snapshot: dict) -> str:
    """Warm tooltip count over the warm-eligible denominator.

    The cold-only single-shot cells are subtracted from the denominator so
    a snapshot that ran every warm-eligible cell reports ``38/38
    warm-eligible`` instead of the misleading ``38/42``.
    """
    cells = snapshot.get("cells") or {}
    cold = (sum(1 for cid in cells if cid in COLD_ONLY_CELL_IDS)
            if isinstance(cells, dict) else 0)
    eligible = max(0, total - cold)
    suffix = f" (+{cold} cold-only)" if cold else ""
    return f"{resolved}/{eligible} warm-eligible{suffix}"


def _multibackend_series_cells(snapshot: dict, summary_key: str) -> str:
    """``resolved/total`` benchmark count for a trend series tooltip.

    Warm series report the warm-eligible denominator (cold-only single-shot
    cells excluded — see Note [Lane 98 warm-eligible denominator]); cold
    series keep the plain ``N/M`` count. Non-JVM series report ``"n/a"``
    without canonical ``accept`` provenance (INV-TEST-004).
    """
    backend = _trend_series_backend(summary_key)
    if (backend is not None and isinstance(snapshot, dict)
            and not backend_has_canonical_accept(snapshot, backend)):
        return "n/a"
    snap_total = max(
        EXPECTED_BACKEND_CELLS,
        len(snapshot.get("cells") or {}) if isinstance(snapshot, dict) else 0,
    )
    if summary_key == "suite_warm":
        summary = snapshot.get("suite_summary") or {}
        resolved = summary.get("paired_cells")
        if not isinstance(resolved, int):
            return "n/a"
        return _warm_eligible_cells_text(
            resolved, max(snap_total, resolved), snapshot)
    if summary_key == "suite_cold":
        summary = snapshot.get("suite_summary") or {}
        resolved = summary.get("paired_cold_cells")
        if not isinstance(resolved, int):
            cold_cells = [
                e for e in (snapshot.get("cells") or {}).values()
                if isinstance(e, dict)
                and isinstance(e.get("cold_ratio"), (int, float))
                and e["cold_ratio"] > 0
            ]
            resolved = len(cold_cells) if cold_cells else None
        return f"{resolved}/{max(snap_total, resolved)}" if isinstance(
            resolved, int) else "n/a"
    summary = snapshot.get(summary_key)
    if not isinstance(summary, dict):
        return "n/a"
    resolved = summary.get("resolved_cells", summary.get("paired_cells"))
    total = summary.get("total_cells", snap_total)
    if isinstance(resolved, int) and isinstance(total, int):
        total = max(total, snap_total, resolved)
    else:
        return f"{resolved}/{total}"
    if summary_key.endswith("_cold"):
        return f"{resolved}/{total}"
    return _warm_eligible_cells_text(resolved, total, snapshot)


# --------------------------------------------------------------------------
# Latest-snapshot multi-backend carry-forward + partial-coverage honesty
# --------------------------------------------------------------------------

#: Backends carried forward onto the latest per-benchmark chart (and
#: summary cards) when the newest snapshot is JVM-only. Only
#: canonical-accept snapshots (INV-TEST-004) qualify as carry sources;
#: ``M == 0`` / missing cells / non-canonical snapshots never carry.
_CARRYFORWARD_BACKENDS: tuple[str, ...] = (
    "graalvm",
    "clr_net10",
    "llvm_phaseb",
    "wasmgc_wasmtime47",
)

#: Compact display names used in carry-forward legend / tooltip labels.
_CARRYFORWARD_SHORT_LABELS: dict[str, str] = {
    "graalvm": "GraalVM 25",
    "clr_net10": "CLR (.NET 10)",
    "llvm_phaseb": "LLVM BC",
    "wasmgc_wasmtime47": "WasmGC",
}

#: Concise legend note rendered on every trendline SVG.
_COVERAGE_LEGEND_NOTE = (
    "\u25cf opacity = coverage N/M (100% solid \u2192 near-transparent 0%; "
    "partial coverage (N<M, geomean may skew)"
)

#: Amber/muted partial-coverage pill suffix + table annotation.
_PARTIAL_PILL_SUFFIX = " \u00b7 partial"


def _positive_finite_number(value: object) -> float | None:
    """Positive finite float for *value*, else None."""
    if (isinstance(value, (int, float)) and not isinstance(value, bool)
            and math.isfinite(value) and value > 0):
        return float(value)
    return None


def _backend_has_renderable_cells(cells: dict, backend: str) -> bool:
    """True when *cells* carry any renderable record for *backend*.

    Either a positive finite warm ratio or an explicit why-not gap
    record counts: a backend with only gaps still renders (as hollow
    gap dots), while a backend with neither stays invisible.
    """
    if not isinstance(cells, dict):
        return False
    keys = _backend_cell_keys(backend)
    for entry in cells.values():
        if not isinstance(entry, dict):
            continue
        if (_positive_finite_number(entry.get(keys["warm_ratio"]))
                is not None):
            return True
        if backend_why_not(entry, backend) is not None:
            return True
    return False


def _backend_cell_coverage(cells: dict, backend: str) -> tuple[int, int]:
    """``(resolved, gaps)`` warm-cell counts for *backend* in *cells*."""
    resolved = 0
    gaps = 0
    if not isinstance(cells, dict):
        return (0, 0)
    keys = _backend_cell_keys(backend)
    for entry in cells.values():
        if not isinstance(entry, dict):
            continue
        if (_positive_finite_number(entry.get(keys["warm_ratio"]))
                is not None):
            resolved += 1
        elif backend_why_not(entry, backend) is not None:
            gaps += 1
    return (resolved, gaps)


def carried_backend_sources(snapshots: list[dict]) -> dict[str, dict]:
    """Most recent canonical carry source per backend missing on latest.

    Walks backward from the newest snapshot: a backend already
    renderable on the latest snapshot needs no carry; otherwise the
    newest earlier snapshot with canonical ``accept`` provenance
    (INV-TEST-004) and at least one renderable per-cell record
    (ratio or why-not gap) becomes the carry source. Snapshots with
    ``M == 0`` / missing cells / non-canonical provenance are skipped
    (they never carry forward illegally). Returns
    ``{backend: {"snap_id", "short", "index", "resolved", "total",
    "gaps"}}``.
    """
    out: dict[str, dict] = {}
    if not snapshots:
        return out
    latest = snapshots[-1]
    if not isinstance(latest, dict):
        return out
    latest_cells = _sanitized_render_cells(latest)
    for backend in _CARRYFORWARD_BACKENDS:
        if _backend_has_renderable_cells(latest_cells, backend):
            continue
        for j in range(len(snapshots) - 2, -1, -1):
            snap = snapshots[j]
            if not isinstance(snap, dict):
                continue
            if (backend in NON_JVM_PROVENANCE_BACKENDS
                    and not backend_has_canonical_accept(snap, backend)):
                continue
            src_cells = _sanitized_render_cells(snap)
            if not _backend_has_renderable_cells(src_cells, backend):
                continue
            summary = snap.get(f"{backend}_warm")
            total = (summary.get("total_cells")
                     if isinstance(summary, dict) else None)
            if not isinstance(total, int) or isinstance(total, bool) \
                    or total <= 0:
                total = EXPECTED_BACKEND_CELLS
            resolved, gaps = _backend_cell_coverage(src_cells, backend)
            out[backend] = {
                "snap_id": str(snap.get("id")),
                "short": short_wave_label(str(snap.get("id"))),
                "index": j,
                "resolved": resolved,
                "total": total,
                "gaps": gaps,
            }
            break
    return out


def apply_backend_carryforward(
        snapshots: list[dict]) -> tuple[dict, dict]:
    """Latest render cells with carried-forward backend records merged in.

    Returns ``(merged_cells, carried)`` where *merged_cells* is the
    sanitized latest snapshot's cells plus the carried backends' warm
    ratio/ms/native + why-not records (latest values always win; only
    cell ids already present on the latest snapshot are annotated), and
    *carried* is :func:`carried_backend_sources` metadata for legend /
    tooltip labeling.
    """
    carried = carried_backend_sources(snapshots)
    base: dict = {}
    if snapshots and isinstance(snapshots[-1], dict):
        base = _sanitized_render_cells(snapshots[-1])
    merged: dict = {
        cid: (dict(entry) if isinstance(entry, dict) else entry)
        for cid, entry in base.items()
    }
    for backend, info in carried.items():
        src = _sanitized_render_cells(snapshots[info["index"]])
        keys = _backend_cell_keys(backend)
        copy_keys = (keys["warm_ratio"], keys["warm_ms"],
                     keys["warm_native_ms"], f"{backend}_why_not")
        for cid, entry in src.items():
            if not isinstance(entry, dict) or cid not in merged:
                continue
            target = merged[cid]
            if not isinstance(target, dict):
                target = {}
                merged[cid] = target
            for key in copy_keys:
                if key in entry and key not in target:
                    target[key] = entry[key]
            failures = entry.get("backend_failures")
            if (isinstance(failures, dict)
                    and isinstance(failures.get(backend), dict)):
                target_failures = target.get("backend_failures")
                if not isinstance(target_failures, dict):
                    target_failures = {}
                    target["backend_failures"] = target_failures
                if backend not in target_failures:
                    target_failures[backend] = failures[backend]
    return merged, carried


_COVERAGE_LEADING_RE = re.compile(r"^\s*(\d+)\s*/\s*(\d+)")


def _parse_cells_coverage(cells_txt: str) -> tuple[int, int] | None:
    """Leading ``N/M`` coverage pair in *cells_txt* (``"n/a"`` -> None).

    Warm tooltips carry a ``"N/M warm-eligible (+K cold-only)"`` suffix;
    only the leading pair feeds opacity/partial-coverage decisions.
    """
    if not isinstance(cells_txt, str) or "/" not in cells_txt:
        return None
    match = _COVERAGE_LEADING_RE.match(cells_txt)
    if not match:
        return None
    try:
        return (int(match.group(1)), int(match.group(2)))
    except (ValueError, AttributeError):
        return None


def _is_full_coverage(coverage: tuple[int, int] | None) -> bool:
    """True only for known full coverage (``N == M`` with ``M > 0``)."""
    return (coverage is not None and len(coverage) == 2
            and isinstance(coverage[0], int)
            and isinstance(coverage[1], int)
            and coverage[1] > 0 and coverage[0] == coverage[1])


def _coverage_alpha(coverage: tuple[int, int] | None) -> float:
    """Continuous opacity in [0.15, 1.00] proportional to N/M (full = 1.00)."""
    if coverage is None or coverage[1] <= 0:
        return 0.35
    ratio = max(0.0, min(1.0, float(coverage[0]) / float(coverage[1])))
    return round(0.15 + 0.85 * ratio, 2)


def _coverage_marker_attrs(color: str,
                            coverage: tuple[int, int] | None) -> str:
    """Circle fragment: continuous fill/stroke opacity weighted by N/M."""
    alpha = _coverage_alpha(coverage)
    partial = "0" if _is_full_coverage(coverage) else "1"
    stroke_a = min(1.0, round(alpha + 0.15, 2))
    return (f'fill="{color}" fill-opacity="{alpha:.2f}" '
            f'stroke="{color}" stroke-opacity="{stroke_a:.2f}" '
            f'stroke-width="1.2" data-partial="{partial}" '
            f'data-coverage-alpha="{alpha:.2f}"')


def _coverage_segment_attrs(color: str, cov_a: tuple[int, int] | None,
                            cov_b: tuple[int, int] | None,
                            width: int = 2) -> str:
    """Segment fragment: opacity weighted by min(N_a/M_a, N_b/M_b)."""
    alpha = min(_coverage_alpha(cov_a), _coverage_alpha(cov_b))
    return (f'stroke="{color}" stroke-opacity="{alpha:.2f}" '
            f'stroke-width="{width}"')


def _partial_coverage_warning(coverage: tuple[int, int] | None) -> str:
    """``[!] Partial coverage (N/M) — ...`` suffix, else ``""``."""
    if not _is_partial_coverage(coverage):
        return ""
    return (f" [!] Partial coverage ({coverage[0]}/{coverage[1]}) "
            "\u2014 geomean not directly comparable to full-suite points")


def _nofib_summary_coverage(summary: object) -> tuple[int, int] | None:
    """``(passed, total)`` for a NoFib summary, else None."""
    if not isinstance(summary, dict):
        return None
    passed = summary.get("passed")
    total = summary.get("total")
    if (isinstance(passed, int) and not isinstance(passed, bool)
            and isinstance(total, int) and not isinstance(total, bool)):
        return (passed, total)
    return None


def common_subset_geomean(
        cells_a: dict, cells_b: dict,
        ratio_key: str = "warm_ratio",
) -> tuple[int, float | None, float | None] | None:
    """Apples-to-apples geomeans over the exact cell intersection.

    Returns ``(K, geo_a, geo_b)`` where ``K`` is the number of cells
    with a positive finite *ratio_key* in BOTH maps (``None`` when a
    map is missing or the intersection is empty).
    """
    if not isinstance(cells_a, dict) or not isinstance(cells_b, dict):
        return None
    vals_a: list[float] = []
    vals_b: list[float] = []
    for cell_id, entry_a in cells_a.items():
        if not isinstance(entry_a, dict):
            continue
        entry_b = cells_b.get(cell_id)
        if not isinstance(entry_b, dict):
            continue
        ratio_a = _positive_finite_number(entry_a.get(ratio_key))
        ratio_b = _positive_finite_number(entry_b.get(ratio_key))
        if ratio_a is None or ratio_b is None:
            continue
        vals_a.append(ratio_a)
        vals_b.append(ratio_b)
    if not vals_a:
        return None
    return (len(vals_a), safe_geomean(vals_a), safe_geomean(vals_b))


def _common_subset_tooltip_suffix(cells_prev: object, cells_cur: object,
                                  ratio_key: str = "warm_ratio") -> str:
    """``common-set (K/K): A→B`` tooltip fragment, else ``""``."""
    if not isinstance(cells_prev, dict) or not isinstance(cells_cur, dict):
        return ""
    result = common_subset_geomean(cells_prev, cells_cur, ratio_key)
    if result is None:
        return ""
    count, geo_prev, geo_cur = result
    return (f" common-set ({count}/{count}): {fmt_ratio(geo_prev)} "
            f"-&gt; {fmt_ratio(geo_cur)}")


# --------------------------------------------------------------------------
# Lane 98: Category Performance Spider, warm-eligible coverage accounting,
# and same-commit cohort transparency
# --------------------------------------------------------------------------
#
# Note [Lane 98 warm-eligible denominator]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Four single-shot harness cells never produce a warm (JIT steady-state)
# measurement by design — their native harness runs once and exits, so
# there is no ``native_warm_ms`` and no warm pair on any backend. They
# are listed in ``COLD_ONLY_CELL_IDS`` and are EXCLUDED from every warm
# ``N/M`` denominator: a snapshot that resolves every warm-eligible cell
# reports ``38/38`` (warm-eligible), never ``38/42``. Missing warm cells
# on any other cell are bucketed by :func:`classify_missing_reason` into
# ``timeout`` / ``compile-fail`` / ``unsupported-primop`` / ``not-run``.
# See Note [INV-TEST-002]: empty/missing cells never fabricate ``1.0x``.
# --------------------------------------------------------------------------

#: Cold-only single-shot cells (warm measurement impossible by design).
COLD_ONLY_CELL_IDS: frozenset[str] = frozenset({
    "bignum-arith-show:sentinel-t22671",
    "compile-module-graph:default",
    "self-compile-hello:backend",
    "self-compile-hello:source_composite",
})

#: Missing-warm-cell reason buckets (classifier priority order).
MISSING_REASONS: tuple[str, ...] = (
    "cold-only",
    "timeout",
    "compile-fail",
    "unsupported-primop",
    "not-run",
)

#: Backends plotted on the category spider. Temurin/GraalVM resolve on the
#: latest snapshot; the rest ride the canonical carry-forward merge
#: (INV-TEST-004: only canonical-``accept`` sources ever carry).
SPIDER_BACKENDS: tuple[str, ...] = (
    "temurin",
    "graalvm",
    "clr_net10",
    "llvm_phaseb",
    "wasmgc_wasmtime47",
)

#: Spider categories: (display name, measurement kind). Bench cells map to
#: a category via :func:`_spider_category`; ``NoFib`` aggregates backend
#: NoFib summaries (carried forward when the latest snapshot has none).
SPIDER_CATEGORIES: tuple[tuple[str, str], ...] = (
    ("Arith & Bignum", "warm"),
    ("Strings & Arrays", "warm"),
    ("Higher-Order & Laziness", "warm"),
    ("Concurrency & STM", "warm"),
    ("Exceptions & FFI", "warm"),
    ("Cold Startup", "cold"),
    ("NoFib", "nofib"),
)

_TIMEOUT_RE = re.compile(
    r"timeout|timed?\s*-?\s*out|deadline|exit_code=124", re.IGNORECASE)
_UNSUPPORTED_RE = re.compile(
    r"unsupported|unknown primop|refuse-|canonical-gap|not supported",
    re.IGNORECASE)
_COMPILE_FAIL_RE = re.compile(
    r"compil|fail|mismatch|error|exception|abort|coredump|segfault",
    re.IGNORECASE)


def _spider_category(cell_id: str) -> str | None:
    """Spider category for a benchmark cell id, else None.

    Cold-only cells (present or historical) always map to ``Cold Startup``.
    Unknown future cells return None so the spider never mislabels them;
    they are reported via ``uncategorized`` in
    :func:`spider_category_geomeans`.
    """
    if not isinstance(cell_id, str):
        return None
    if (cell_id in COLD_ONLY_CELL_IDS
            or cell_id.startswith(("compile-module-graph:",
                                   "self-compile-hello:"))):
        return "Cold Startup"
    if cell_id.startswith((
            "bignum-arith-show:", "carry-overflow:", "collatz:", "fib:",
            "integer-divmod:", "primes:", "rfib:", "tak:", "tail-sum:",
            "thunk-sieve:", "wheel-sieve1:", "word-bitops:")):
        return "Arith & Bignum"
    if cell_id.startswith((
            "addr-scan-copy:", "bytearray-compare-copy:",
            "bytestring-builder-binary:", "json-parse-render:")):
        return "Strings & Arrays"
    if cell_id.startswith((
            "higher-order-pap:", "nqueens:", "rb-tree-map:")):
        return "Higher-Order & Laziness"
    if cell_id.startswith((
            "atomic-primops-cas:", "mvar-pingpong:", "stm-",
            "thread-enumerate:", "thread-ring:")):
        return "Concurrency & STM"
    if cell_id.startswith((
            "exception-catch-unwind:", "ffi-downcall-upcall:")):
        return "Exceptions & FFI"
    return None


def _spider_ratio_key(backend: str, kind: str) -> str:
    """Cell ratio key for *backend* under spider measurement *kind*."""
    if kind == "cold":
        if backend == "temurin":
            return "cold_ratio"
        return f"{backend}_cold_ratio"
    if backend == "temurin":
        return "warm_ratio"
    return f"{backend}_warm_ratio"


def classify_missing_reason(
        cell_id: str, why: dict | None) -> str:
    """Bucket a missing warm cell into one of :data:`MISSING_REASONS`.

    ``cold-only`` wins for the design-cold cells; ``not-run`` covers both
    cells with no failure record at all and records whose status text
    matches no failure bucket (the raw status stays visible in the
    accounting table so nothing is hidden).
    """
    if cell_id in COLD_ONLY_CELL_IDS:
        return "cold-only"
    if not isinstance(why, dict):
        return "not-run"
    text = f"{why.get('status') or ''} {why.get('reason') or ''}"
    if _TIMEOUT_RE.search(text):
        return "timeout"
    if _UNSUPPORTED_RE.search(text):
        return "unsupported-primop"
    if _COMPILE_FAIL_RE.search(text):
        return "compile-fail"
    return "not-run"


def warm_eligible_cell_ids(cells: dict) -> list[str]:
    """Cell ids eligible for a warm measurement (cold-only excluded)."""
    if not isinstance(cells, dict):
        return []
    return sorted(
        cid for cid, entry in cells.items()
        if isinstance(entry, dict) and cid not in COLD_ONLY_CELL_IDS)


def coverage_accounting(
        cells: dict,
        backends: tuple[str, ...] = SPIDER_BACKENDS,
) -> dict[str, dict]:
    """Per-backend warm coverage over the warm-eligible denominator.

    Returns ``{backend: {"resolved", "eligible", "missing", "cold_only"}}``
    where ``missing`` maps each reason in :data:`MISSING_REASONS` to the
    sorted cell ids bucketed there (empty buckets included) and
    ``cold_only`` lists the cold-only cells present in *cells*.
    """
    eligible = warm_eligible_cell_ids(cells)
    out: dict[str, dict] = {}
    for backend in backends:
        rkey = _spider_ratio_key(backend, "warm")
        resolved = 0
        missing: dict[str, list[str]] = {reason: [] for reason in MISSING_REASONS}
        for cid in eligible:
            entry = cells.get(cid)
            ratio = (_positive_finite_number(entry.get(rkey))
                     if isinstance(entry, dict) else None)
            if ratio is not None:
                resolved += 1
                continue
            why = (backend_why_not(entry, backend)
                   if isinstance(entry, dict) else None)
            missing[classify_missing_reason(cid, why)].append(cid)
        out[backend] = {
            "resolved": resolved,
            "eligible": len(eligible),
            "missing": missing,
            "cold_only": sorted(
                cid for cid in cells if cid in COLD_ONLY_CELL_IDS),
        }
    return out


def _nofib_spider_sources(snapshots: list[dict]) -> dict[str, dict]:
    """Most-recent NoFib geomean per backend (walking back from latest).

    Temurin prefers ``nofib_summary`` over ``nofib_norm_summary``; GraalVM
    prefers ``graal_nofib_summary`` over ``graal_nofib_norm_summary``.
    Non-JVM slots resolve only with canonical ``accept`` provenance
    (INV-TEST-004). Each entry carries ``geomean``/``passed``/``total``/
    ``snapshot`` so tooltips stay honest about the source wave.
    """
    wants: dict[str, tuple[str, ...]] = {
        "temurin": ("nofib_summary", "nofib_norm_summary"),
        "graalvm": ("graal_nofib_summary", "graal_nofib_norm_summary"),
        "clr_net10": ("clr_nofib_summary",),
        "llvm_phaseb": ("llvm_phaseb_nofib_summary",),
        "wasmgc_wasmtime47": ("wasmgc_nofib_summary",),
    }
    out: dict[str, dict] = {}
    for snap in reversed(snapshots):
        if not isinstance(snap, dict):
            continue
        for backend, slots in wants.items():
            if backend in out:
                continue
            if (backend in NON_JVM_PROVENANCE_BACKENDS
                    and not backend_has_canonical_accept(snap, backend)):
                continue
            for slot in slots:
                summary = snap.get(slot)
                if not isinstance(summary, dict):
                    continue
                value = _positive_finite_number(summary.get("geomean_ratio"))
                if value is None:
                    continue
                coverage = _nofib_summary_coverage(summary)
                out[backend] = {
                    "geomean": value,
                    "passed": coverage[0] if coverage else 0,
                    "total": coverage[1] if coverage else 0,
                    "snapshot": str(snap.get("id")),
                }
                break
    return out


def spider_category_geomeans(
        render_cells: dict,
        snapshots: list[dict] | None = None,
) -> tuple[list[str], dict[str, dict[str, dict]], list[str]]:
    """Per-category geomeans for the spider chart (INV-TEST-002 safe).

    Returns ``(categories, series, uncategorized)`` where ``series`` maps
    ``backend -> category -> {"geomean", "resolved", "total", "kind",
    "source"}``. Backends/categories with no positive finite ratio simply
    have no entry — callers must skip them, never fabricate ``1.0x``.
    ``uncategorized`` lists warm-eligible cells no category claimed.
    """
    categories = [name for name, _ in SPIDER_CATEGORIES]
    kinds = {name: kind for name, kind in SPIDER_CATEGORIES}
    series: dict[str, dict[str, dict]] = {}
    uncategorized: list[str] = []
    cells = render_cells if isinstance(render_cells, dict) else {}
    # B3: index each cell's category ONCE (was: re-scanned per
    # backend x category, O(B*C*N) `_spider_category` evaluations).
    cat_of_cell: dict[str, str | None] = {
        cid: _spider_category(cid) for cid in cells
    }
    members_of_cat: dict[str, list[str]] = {name: [] for name in categories}
    for cid, cat in cat_of_cell.items():
        if cat in members_of_cat:
            members_of_cat[cat].append(cid)
    for backend in SPIDER_BACKENDS:
        for name in categories:
            kind = kinds[name]
            if kind == "nofib":
                continue
            rkey = _spider_ratio_key(backend, kind)
            cat_cells = members_of_cat[name]
            ratios = [
                _positive_finite_number(cells[cid].get(rkey))
                for cid in cat_cells
                if isinstance(cells.get(cid), dict)
            ]
            ratios = [r for r in ratios if r is not None]
            value = safe_geomean(ratios) if ratios else None
            if value is None:
                continue
            series.setdefault(backend, {})[name] = {
                "geomean": value,
                "resolved": len(ratios),
                "total": len(cat_cells),
                "kind": kind,
                "source": "cells",
            }
    if snapshots:
        for backend, nofib in _nofib_spider_sources(snapshots).items():
            if backend not in SPIDER_BACKENDS:
                continue
            series.setdefault(backend, {})["NoFib"] = {
                "geomean": nofib["geomean"],
                "resolved": nofib["passed"],
                "total": nofib["total"],
                "kind": "nofib",
                "source": nofib["snapshot"],
            }
    for cid in warm_eligible_cell_ids(cells):
        if _spider_category(cid) is None:
            uncategorized.append(cid)
    present = [name for name in categories
               if any(name in cats for cats in series.values())]
    return (present, series, sorted(uncategorized))


def commit_cohort_status(
        history: dict,
        render_cells: dict | None = None,
        carried: dict | None = None,
) -> dict:
    """Same-vs-mixed commit cohort for every plotted backend.

    Temurin/GraalVM resolve on the latest snapshot commit; carried-forward
    backends resolve on their carry-source snapshot commit. ``state`` is
    ``"same"`` only when every plotted backend shares one exact commit
    SHA, else ``"mixed"`` (``"unknown"`` when nothing is plotted).
    """
    snapshots = [s for s in history.get("snapshots", [])
                 if isinstance(s, dict)]
    if not snapshots:
        return {"state": "unknown", "entries": [], "latest_commit": None,
                "latest_id": None}
    latest = snapshots[-1]
    latest_commit = latest.get("commit")
    latest_id = str(latest.get("id"))
    if render_cells is None:
        render_cells = _sanitized_render_cells(latest)
    if carried is None:
        carried = carried_backend_sources(snapshots)
    entries: list[dict] = []
    cells = render_cells if isinstance(render_cells, dict) else {}
    for backend in ("temurin", "graalvm"):
        if backend not in SPIDER_BACKENDS:
            continue
        rkey = _spider_ratio_key(backend, "warm")
        resolved = sum(
            1 for entry in cells.values()
            if isinstance(entry, dict)
            and _positive_finite_number(entry.get(rkey)) is not None)
        if not resolved and backend != "temurin":
            continue
        entries.append({
            "backend": backend,
            "label": BACKENDS[backend]["label"],
            "commit": latest_commit,
            "snapshot": latest_id,
            "carried": False,
            "resolved": resolved,
        })
    for backend, info in (carried or {}).items():
        if backend not in SPIDER_BACKENDS:
            continue
        idx = info.get("index")
        src = (snapshots[idx] if isinstance(idx, int) and 0 <= idx < len(snapshots)
               else {})
        entries.append({
            "backend": backend,
            "label": _CARRYFORWARD_SHORT_LABELS.get(
                backend, BACKENDS.get(backend, {}).get("label", backend)),
            "commit": src.get("commit") if isinstance(src, dict) else None,
            "snapshot": info.get("snap_id"),
            "carried": True,
            "resolved": info.get("resolved", 0),
        })
    commits = {entry["commit"] for entry in entries
               if entry.get("commit")}
    if not entries:
        state = "unknown"
    elif len(commits) <= 1:
        state = "same"
    else:
        state = "mixed"
    return {"state": state, "entries": entries,
            "latest_commit": latest_commit, "latest_id": latest_id}


def _short_sha(sha: object) -> str:
    """First 9 hex chars of a commit SHA for pill display."""
    text = str(sha) if sha is not None else ""
    return text[:9] if text else "unknown"


def cohort_backend_cells(
        history: dict,
        latest_cells: dict,
        carried: dict | None,
) -> dict[str, dict]:
    """Per-backend cells at each plotted backend's own commit.

    Temurin/GraalVM use the latest snapshot cells; carried-forward backends
    use their carry-source snapshot cells so ``Why N < M`` accounting always
    reflects the commit the numbers were actually measured at.
    """
    snapshots = [s for s in history.get("snapshots", [])
                 if isinstance(s, dict)]
    out: dict[str, dict] = {
        "temurin": latest_cells,
        "graalvm": latest_cells,
    }
    for backend, info in (carried or {}).items():
        if backend not in SPIDER_BACKENDS:
            continue
        idx = info.get("index")
        if isinstance(idx, int) and 0 <= idx < len(snapshots):
            out[backend] = _sanitized_render_cells(snapshots[idx])
    return out


def cohort_coverage_accounting(
        history: dict,
        latest_cells: dict,
        carried: dict | None,
) -> tuple[dict[str, dict], dict[str, dict]]:
    """``(accounting, cells_by_backend)`` at each backend's own commit."""
    cells_by_backend = cohort_backend_cells(history, latest_cells, carried)
    accounting: dict[str, dict] = {}
    for backend, cells in cells_by_backend.items():
        accounting[backend] = coverage_accounting(cells, (backend,))[backend]
    return (accounting, cells_by_backend)


def render_cohort_pill_html(status: dict) -> str:
    """Commit-cohort transparency pill (green same / amber mixed).

    Green ``Same-commit cohort (<sha>)`` only when every plotted backend
    shares the exact commit SHA; otherwise amber ``Mixed-commit
    carry-forward`` listing each backend group with its exact SHA so
    commit/wave drift is visible rather than hidden.
    """
    if not isinstance(status, dict):
        return ""
    state = status.get("state")
    entries = status.get("entries") or []
    if state not in ("same", "mixed") or not entries:
        return ""
    detail = "; ".join(
        f"{entry.get('label', entry.get('backend'))} @ "
        f"{entry.get('commit')} ({entry.get('snapshot')})"
        for entry in entries)
    if state == "same":
        sha = _short_sha(entries[0].get("commit"))
        return (
            '<span class="cohort-pill cohort-same" role="status" '
            f'title="{xml_escape(detail)}">Same-commit cohort '
            f"({xml_escape(sha)})</span>")
    groups: dict[str, list[str]] = {}
    for entry in entries:
        groups.setdefault(
            str(entry.get("commit") or "unknown"),
            []).append(str(entry.get("label", entry.get("backend"))))
    group_txt = " \u00b7 ".join(
        f"{'/'.join(labels)} @ {_short_sha(sha)}"
        for sha, labels in groups.items())
    return (
        '<span class="cohort-pill cohort-mixed" role="status" '
        f'title="{xml_escape(detail)}">Mixed-commit carry-forward '
        f"({xml_escape(group_txt)})</span>")


def render_cohort_markdown_line(status: dict) -> str:
    """One-line cohort statement for ``PERF-DASHBOARD.md``."""
    if not isinstance(status, dict):
        return ""
    state = status.get("state")
    entries = status.get("entries") or []
    if state not in ("same", "mixed") or not entries:
        return ""
    if state == "same":
        return (f"Commit cohort: same-commit "
                f"(`{_short_sha(entries[0].get('commit'))}`).")
    groups: dict[str, list[str]] = {}
    for entry in entries:
        groups.setdefault(
            str(entry.get("commit") or "unknown"),
            []).append(str(entry.get("label", entry.get("backend"))))
    group_txt = " \u00b7 ".join(
        f"{'/'.join(labels)} @ {_short_sha(sha)}"
        for sha, labels in groups.items())
    return f"Commit cohort: mixed-commit carry-forward ({group_txt})."


def svg_spider(
        categories: list[str],
        series: dict[str, dict[str, dict]],
        accounting: dict[str, dict] | None = None,
        carried: dict | None = None,
        width: int = 880,
        height: int = 580,
) -> str:
    """Category Performance Spider/Radar on a log10 radial scale.

    Rings at 0.5x, 1.0x (dashed parity), 2.0x, 5.0x, 10.0x (extended when a
    category exceeds 10x); closer to the center means faster. Backends with
    no resolved category leave a gap — missing data is never rendered as
    ``1.0x`` (INV-TEST-002). Every marker carries a hover ``<title>``
    with the exact category geomean and ``N/M`` cell coverage.
    """
    if not categories or not series:
        return ""
    plotted = [b for b in SPIDER_BACKENDS if b in series]
    if not plotted:
        return ""
    vmax = 0.0
    for backend in plotted:
        for name in categories:
            point = series[backend].get(name)
            if isinstance(point, dict):
                value = _positive_finite_number(point.get("geomean"))
                if value is not None:
                    vmax = max(vmax, value)
    if not (vmax > 0 and math.isfinite(vmax)):
        return ""
    ticks = [0.5, 1.0, 2.0, 5.0, 10.0]
    while vmax > ticks[-1] and len(ticks) < 10:
        ticks.append(ticks[-1] * 2.0)
    lo = math.log10(0.5)
    hi = math.log10(ticks[-1])
    cx = width / 2.0
    cy = 252.0
    radius = 195.0

    def radius_of(value: float) -> float:
        frac = (math.log10(value) - lo) / (hi - lo)
        return max(7.0, min(radius, frac * radius))

    def point_of(index: int, value: float) -> tuple[float, float]:
        angle = -math.pi / 2.0 + index * 2.0 * math.pi / len(categories)
        rad = radius_of(value)
        return (cx + rad * math.cos(angle), cy + rad * math.sin(angle))

    parts = [
        f'<svg viewBox="0 0 {width} {height}" role="img" '
        'aria-label="Category performance spider: per-category geomean '
        'ratio vs native GHC on a log10 radial scale. 1.0x dashed ring is '
        'parity; closer to the center is faster.">',
        "<title>Category performance spider: per-category geomean ratio "
        "vs native GHC (log10 radial scale; 1.0x dashed parity; closer to "
        "center is faster; missing points mean no data, never 1.0x)"
        "</title>",
    ]
    for tick in ticks:
        rad = radius_of(tick)
        dash_attr = 'stroke-dasharray="6 4" ' if tick == 1.0 else ""
        parts.append(
            f'<circle cx="{cx:.1f}" cy="{cy:.1f}" r="{rad:.1f}" fill="none" '
            'stroke="currentColor" stroke-opacity="0.25" '
            f"{dash_attr}/>"
        )
        label = "1.0x parity" if tick == 1.0 else f"{tick:g}x"
        parts.append(
            f'<text x="{cx:.1f}" y="{cy - rad - 4:.1f}" text-anchor="middle" '
            'font-size="10" fill="currentColor" fill-opacity="0.75">'
            f"{xml_escape(label)}</text>"
        )
    for index, name in enumerate(categories):
        angle = -math.pi / 2.0 + index * 2.0 * math.pi / len(categories)
        ex = cx + radius * math.cos(angle)
        ey = cy + radius * math.sin(angle)
        parts.append(
            f'<line x1="{cx:.1f}" y1="{cy:.1f}" x2="{ex:.1f}" y2="{ey:.1f}" '
            'stroke="currentColor" stroke-opacity="0.25"/>'
        )
        lx = cx + (radius + 22.0) * math.cos(angle)
        ly = cy + (radius + 22.0) * math.sin(angle)
        cos_a = math.cos(angle)
        anchor = ("start" if cos_a > 0.3 else
                  "end" if cos_a < -0.3 else "middle")
        parts.append(
            f'<text x="{lx:.1f}" y="{ly:.1f}" text-anchor="{anchor}" '
            'font-size="11" fill="currentColor" fill-opacity="0.9">'
            f"{xml_escape(name)}</text>"
        )
    for backend in plotted:
        color = BACKENDS[backend]["color"]
        label = BACKENDS[backend]["label"]
        coords: list[tuple[float, float] | None] = []
        for index, name in enumerate(categories):
            point = series[backend].get(name)
            value = (_positive_finite_number(point.get("geomean"))
                     if isinstance(point, dict) else None)
            coords.append(point_of(index, value) if value else None)
        for index in range(len(categories)):
            other = (index + 1) % len(categories)
            if coords[index] is None or coords[other] is None:
                continue
            x1, y1 = coords[index]  # type: ignore[misc]
            x2, y2 = coords[other]  # type: ignore[misc]
            parts.append(
                f'<line x1="{x1:.1f}" y1="{y1:.1f}" x2="{x2:.1f}" y2="{y2:.1f}" '
                f'stroke="{color}" stroke-width="2" stroke-linecap="round"/>'
            )
        if all(coord is not None for coord in coords):
            pts = " ".join(
                f"{coord[0]:.1f},{coord[1]:.1f}"  # type: ignore[index]
                for coord in coords if coord is not None)
            parts.append(
                f'<polygon points="{pts}" fill="{color}" fill-opacity="0.07" '
                'stroke="none"/>'
            )
        for index, name in enumerate(categories):
            if coords[index] is None:
                continue
            point = series[backend].get(name)
            value = (point or {}).get("geomean")
            resolved = (point or {}).get("resolved", 0)
            total = (point or {}).get("total", 0)
            kind = (point or {}).get("kind", "warm")
            unit = ("cold cells" if kind == "cold"
                    else "benchmarks" if kind == "nofib" else "warm cells")
            source = (point or {}).get("source", "")
            src_txt = (f", from {source}" if kind == "nofib" and source
                       and source != "cells" else "")
            tip = (f"{label} \u00b7 {name}: {fmt_ratio(value)} geomean "
                   f"({resolved}/{total} {unit}{src_txt})")
            x, y = coords[index]  # type: ignore[misc]
            parts.append(
                f'<circle cx="{x:.1f}" cy="{y:.1f}" r="4.5" fill="{color}">'
                f"<title>{xml_escape(tip)}</title></circle>"
            )
    legend_y = cy + radius + 44.0
    lx = 16.0
    for backend in plotted:
        color = BACKENDS[backend]["color"]
        label = BACKENDS[backend]["label"]
        acct = (accounting or {}).get(backend, {})
        cov = ""
        if isinstance(acct, dict) and acct.get("eligible"):
            cov = f" {acct['resolved']}/{acct['eligible']} warm-eligible"
            carry = (carried or {}).get(backend)
            if carry is not None:
                cov += f" (carried from {carry.get('snap_id')})"
        parts.append(
            f'<circle cx="{lx + 6:.1f}" cy="{legend_y - 4:.1f}" r="5" '
            f'fill="{color}"/>'
            f'<text x="{lx + 16:.1f}" y="{legend_y:.1f}" font-size="11" '
            'fill="currentColor" fill-opacity="0.9">'
            f"{xml_escape(label + cov)}</text>"
        )
        lx += 16 + 7 * (len(label + cov)) + 26.0
        if lx > width - 40:
            lx = 16.0
            legend_y += 18.0
    parts.append(
        f'<text x="{cx:.1f}" y="{legend_y + 22:.1f}" text-anchor="middle" '
        'font-size="11" fill="currentColor" fill-opacity="0.75">'
        "Log10 radial scale; 1.0x dashed ring is parity with native GHC; "
        "closer to the center is faster; gaps mean no data (never 1.0x)."
        "</text>"
    )
    parts.append("</svg>")
    return "\n".join(parts)


def _missing_reason_summary(missing: dict[str, list[str]]) -> str:
    """Compact ``reason(n)`` summary for tooltips (non-empty reasons)."""
    bits = [f"{reason}({len(cells)})"
            for reason in MISSING_REASONS
            if (cells := missing.get(reason))]
    return ", ".join(bits) if bits else "complete"


def render_coverage_accounting_html(
        accounting: dict[str, dict],
        render_cells: dict,
        snapshots: list[dict] | None = None,
) -> str:
    """Collapsible ``Why N < M`` coverage accounting (HTML ``<details>``).

    Every plotted backend shows its warm ``N/M`` over the warm-eligible
    denominator plus exact counts and cell names per missing reason; the
    cold-only single-shot cells are listed once as excluded-by-design
    (present and snapshot-absent alike).
    """
    if not isinstance(accounting, dict) or not accounting:
        return ""
    cells = render_cells if isinstance(render_cells, dict) else {}
    present_cold = sorted(cid for cid in cells if cid in COLD_ONLY_CELL_IDS)
    absent_cold = sorted(cid for cid in COLD_ONLY_CELL_IDS if cid not in cells)
    head = ("<tr><th>Backend</th><th>Warm N/M "
            "(warm-eligible)</th>" + "".join(
                f"<th>{xml_escape(reason)}</th>"
                for reason in MISSING_REASONS) + "</tr>")
    rows: list[str] = []
    for backend in SPIDER_BACKENDS:
        acct = accounting.get(backend)
        if not isinstance(acct, dict):
            continue
        label = BACKENDS.get(backend, {}).get("label", backend)
        tip = (f"{label}: {acct['resolved']}/{acct['eligible']} "
               f"warm-eligible; {_missing_reason_summary(acct['missing'])}")
        tds = [f"<td>{xml_escape(label)}</td>",
               f"<td class='num' title=\"{xml_escape(tip)}\">"
               f"{acct['resolved']}/{acct['eligible']}</td>"]
        for reason in MISSING_REASONS:
            names = acct["missing"].get(reason, [])
            if not names:
                tds.append("<td class='num'>0</td>")
                continue
            listed = "<br>".join(
                f"<code>{xml_escape(cid)}</code>" for cid in names)
            tds.append(f"<td class='num'>{len(names)}<br>{listed}</td>")
        rows.append("<tr>" + "".join(tds) + "</tr>")
    cold_note = (
        "Cold-only single-shot cells (no warm measurement by design, "
        "excluded from every warm M): "
        + (", ".join(f"<code>{xml_escape(cid)}</code>" for cid in present_cold)
           if present_cold else "none on this snapshot")
        + ". Snapshot-absent cold-only cells: "
        + (", ".join(f"<code>{xml_escape(cid)}</code>" for cid in absent_cold)
           if absent_cold else "none")
        + ".")
    return (
        '<details class="fold-section">'
        "<summary>Coverage accounting (Why N &lt; M) \u2014 warm-eligible "
        "denominator with exact missing-cell reasons</summary>"
        f"<p>{cold_note}</p>"
        "<table>" + head + "".join(rows) + "</table></details>"
    )


def render_spider_markdown(
        categories: list[str],
        series: dict[str, dict[str, dict]],
) -> str:
    """Spider category geomeans as a Markdown table."""
    plotted = [b for b in SPIDER_BACKENDS if b in series]
    if not categories or not plotted:
        return ""
    header = ("| Category | "
              + " | ".join(BACKENDS[b]["label"] for b in plotted) + " |")
    out = ["### Category spider (per-category geomean vs native)", "",
           header, "| --- | " + " | ".join(["---"] * len(plotted)) + " |"]
    for name in categories:
        cells_out = []
        for backend in plotted:
            point = series[backend].get(name)
            if not isinstance(point, dict):
                cells_out.append("n/a")
                continue
            cells_out.append(
                f"{fmt_ratio(point.get('geomean'))} "
                f"({point.get('resolved')}/{point.get('total')})")
        out.append("| " + name + " | " + " | ".join(cells_out) + " |")
    out += [""]
    return "\n".join(out)


def render_coverage_accounting_markdown(
        accounting: dict[str, dict],
        render_cells: dict,
) -> str:
    """``Why N < M`` coverage accounting as Markdown."""
    if not isinstance(accounting, dict) or not accounting:
        return ""
    cells = render_cells if isinstance(render_cells, dict) else {}
    present_cold = sorted(cid for cid in cells if cid in COLD_ONLY_CELL_IDS)
    absent_cold = sorted(cid for cid in COLD_ONLY_CELL_IDS if cid not in cells)
    out = ["### Coverage accounting (Why N < M)", "",
           "Warm-eligible denominator: cold-only single-shot cells are "
           "excluded by design. Present cold-only: "
           + (", ".join(f"`{cid}`" for cid in present_cold)
              if present_cold else "none")
           + ". Snapshot-absent cold-only: "
           + (", ".join(f"`{cid}`" for cid in absent_cold)
              if absent_cold else "none")
           + ".",
           ""]
    for backend in SPIDER_BACKENDS:
        acct = accounting.get(backend)
        if not isinstance(acct, dict):
            continue
        label = BACKENDS.get(backend, {}).get("label", backend)
        bits = [f"{acct['resolved']}/{acct['eligible']} warm-eligible"]
        for reason in MISSING_REASONS:
            names = acct["missing"].get(reason, [])
            if not names:
                continue
            bits.append(f"{reason} ({len(names)}): "
                        + ", ".join(f"`{cid}`" for cid in names))
        out.append(f"- {label}: " + "; ".join(bits))
    out += [""]
    return "\n".join(out)


def svg_multibackend_trend(snapshots: list[dict], width: int = 880,
                           height: int = 460) -> str:
    """Per-backend warm/cold geomean trends on the shared log10 axis.

    Every series skips snapshots where it has no resolved cells, splitting
    the polyline into gap-free runs so partial backend bring-up never
    breaks the SVG path or the ``log10`` axis scaling (parity ``1.00x``
    stays ``0.0``). Hover tooltips carry the exact ``(ratio,
    resolved/total)`` per backend.
    """
    series_values: list[list[float | None]] = []
    for summary_key, _, _, _ in _MULTIBACKEND_TREND_SERIES:
        series_values.append(
            [_multibackend_series_value(snap, summary_key) for snap in snapshots])
    nums = [v for series in series_values for v in series
            if isinstance(v, float)]
    if not nums:
        return "<svg><text>No backend data</text></svg>"
    displays: list[tuple[str, str, str, str]] = []
    shorts = snapshot_short_labels(snapshots)
    for snap, short in zip(snapshots, shorts):
        full_id = str(snap.get("id"))
        full_commit = str(snap.get("commit"))
        commit_disp = _rot_truncate(full_commit, _ROT_COMMIT_BUDGET)
        suffix = f" ({commit_disp})"
        id_disp = _rot_truncate(
            short, _ROT_LABEL_MAX_VISUAL - _rot_visual_width(suffix))
        displays.append((full_id, full_commit, id_disp, suffix))
    longest = max(
        [_rot_visual_width(id_disp + suffix)
         for _, _, id_disp, suffix in displays] + [0.0])
    rad = math.radians(_ROT_LABEL_ANGLE)
    cos_a, sin_a = abs(math.cos(rad)), abs(math.sin(rad))
    margin = {
        "l": max(180, math.ceil(cos_a * longest + sin_a * _ROT_ASCENT + _ROT_PAD)),
        "r": 24,
        "t": 20,
        "b": max(160, math.ceil(
            10 + sin_a * longest + cos_a * _ROT_DESCENT + _ROT_PAD)),
    }
    plot_w = width - margin["l"] - margin["r"]
    plot_h = height - margin["t"] - margin["b"]
    lo = min(-1.0 / math.log(10), math.floor(math.log10(min(nums))))
    hi = max(1, math.ceil(math.log10(max(nums))))
    if hi <= lo:
        hi = lo + 1

    def y_of(ratio: float) -> float:
        frac = (_trend_log_pos(ratio) - lo) / (hi - lo)
        return margin["t"] + (1.0 - frac) * plot_h

    def x_of(i: int, n: int) -> float:
        if n == 1:
            return margin["l"] + plot_w / 2
        return margin["l"] + i / (n - 1) * plot_w

    parts = [
        f'<svg viewBox="0 0 {width} {height}" role="img" '
        'aria-label="Multi-backend geomean trend, log10 y-axis">'
    ]
    base_y = margin["t"] + plot_h
    parts.append(
        f'<line x1="{margin["l"]}" y1="{base_y:.1f}" '
        f'x2="{width - margin["r"]}" y2="{base_y:.1f}" stroke="#e5e7eb"/>'
        f'<text x="{margin["l"] - 8}" y="{base_y + 4:.1f}" text-anchor="end" '
        'font-size="11" fill="#4b5563">0x</text>'
    )
    if lo < _trend_log_pos(0.5):
        y_half = y_of(0.5)
        parts.append(
            f'<line x1="{margin["l"]}" y1="{y_half:.1f}" '
            f'x2="{width - margin["r"]}" y2="{y_half:.1f}" stroke="#e5e7eb"/>'
            f'<text x="{margin["l"] - 8}" y="{y_half + 4:.1f}" '
            'text-anchor="end" font-size="11" fill="#4b5563">0.50x</text>'
        )
    y_parity = y_of(1.0)
    parts.append(
        f'<line x1="{margin["l"]}" y1="{y_parity:.1f}" '
        f'x2="{width - margin["r"]}" y2="{y_parity:.1f}" stroke="#9ca3af" '
        'stroke-dasharray="3,3"/>'
        f'<text x="{margin["l"] - 8}" y="{y_parity + 4:.1f}" text-anchor="end" '
        f'font-size="11" fill="#4b5563">{fmt_ratio(1.0)}</text>'
    )
    for tick in LOG_TICKS_HTML:
        if tick < 1.0 or tick > 10 ** hi:
            continue
        if tick == 1.0:
            continue
        y = y_of(tick)
        parts.append(
            f'<line x1="{margin["l"]}" y1="{y:.1f}" x2="{width - margin["r"]}" '
            f'y2="{y:.1f}" stroke="#e5e7eb"/>'
            f'<text x="{margin["l"] - 8}" y="{y + 4:.1f}" text-anchor="end" '
            f'font-size="11" fill="#4b5563">{fmt_ratio(tick)}</text>'
        )
    n = len(snapshots)
    parts.append(
        f'<text x="{margin["l"]}" y="13" font-size="11" fill="#6b7280" '
        f'class="coverage-note">{xml_escape(_COVERAGE_LEGEND_NOTE)}</text>'
    )
    for series_idx, (summary_key, backend, label, _dashed) in enumerate(
            _MULTIBACKEND_TREND_SERIES):
        values = series_values[series_idx]
        if not any(isinstance(v, float) for v in values):
            continue
        color = BACKENDS[backend]["color"]
        family = BACKENDS[backend]["family"]
        indexed = [(i, v) for i, v in enumerate(values)
                   if isinstance(v, float)]
        coverages = {
            i: _parse_cells_coverage(
                _multibackend_series_cells(snapshots[i], summary_key))
            for i, _ in indexed
        }
        # Gap-free runs: connect only consecutive resolved snapshots;
        # each segment is solid only when BOTH endpoints are
        # full-coverage, dashed (5 3) whenever either is partial.
        runs: list[list[tuple[int, float]]] = []
        for i, v in indexed:
            if runs and i == runs[-1][-1][0] + 1:
                runs[-1].append((i, v))
            else:
                runs.append([(i, v)])
        parts.append(
            f'<g data-backend="{xml_escape(summary_key)}" '
            f'data-family="{xml_escape(family)}">')
        for run in runs:
            for (i, v), (j, w) in zip(run, run[1:]):
                seg = _coverage_segment_attrs(
                    color, coverages[i], coverages[j])
                parts.append(
                    f'<line x1="{x_of(i, n):.1f}" y1="{y_of(v):.1f}" '
                    f'x2="{x_of(j, n):.1f}" y2="{y_of(w):.1f}" '
                    f'fill="none" {seg}/>'
                )
        for i, v in indexed:
            cells_txt = _multibackend_series_cells(snapshots[i], summary_key)
            marker = _coverage_marker_attrs(color, coverages[i])
            warn = xml_escape(
                _partial_coverage_warning(coverages[i]))
            parts.append(
                f'<circle cx="{x_of(i, n):.1f}" cy="{y_of(v):.1f}" r="4" '
                f'{marker}>'
                f"<title>{xml_escape(label)}: {fmt_ratio(v)} "
                f"({xml_escape(cells_txt)}"
                f"{_cells_tooltip_noun(cells_txt)}){warn}</title></circle>"
            )
        parts.append("</g>")
    y_lab = base_y + 10
    parts.append(
        f'<line x1="{margin["l"]}" y1="{base_y:.1f}" '
        f'x2="{width - margin["r"]}" y2="{base_y:.1f}" stroke="#9ca3af"/>'
    )
    for i, (full_id, full_commit, id_disp, suffix) in enumerate(displays):
        x = x_of(i, n)
        parts.append(
            f'<line x1="{x:.1f}" y1="{base_y:.1f}" x2="{x:.1f}" '
            f'y2="{base_y + 5:.1f}" stroke="#9ca3af"/>'
            f'<text transform="rotate({_ROT_LABEL_ANGLE:g}, {x:.1f}, {y_lab:.1f})" '
            f'x="{x:.1f}" y="{y_lab:.1f}" text-anchor="end" '
            f'font-size="11" fill="#1f2937">{xml_escape(id_disp)}'
            f'<tspan fill="#6b7280" font-size="10">{xml_escape(suffix)}</tspan>'
            f"<title>{xml_escape(full_id)} @ {xml_escape(full_commit)}</title></text>"
        )
    parts.append("</svg>")
    return "".join(parts)


def _latest_multibackend_snapshot(history: dict) -> dict | None:
    """Latest snapshot carrying any CLR/LLVM backend data, else None."""
    for snap in reversed(history.get("snapshots", []) or []):
        if isinstance(snap, dict) and snapshot_has_multibackend(snap):
            return snap
    return None


def render_quarantine_archive_html(history: dict) -> str:
    """Quarantined synthetic-kernel archive section (HTML)."""
    snapshots = [s for s in history.get("snapshots", []) or []
                 if isinstance(s, dict) and _snapshot_archive(s)]
    if not snapshots:
        return ""
    parts = [
        f"<h2>{xml_escape(QUARANTINE_SECTION_TITLE)}</h2>",
        "<p>Hand-emitted synthetic kernel corpora are NEVER head-to-head "
        "<code>.hs</code>-compiler ratios. They are quarantined here until "
        "<code>run_canonical_multibackend.py</code> pairs real canonical "
        "<code>.hs</code> cells with identical argv and byte-identical "
        "stdout (INV-TEST-004).</p>",
    ]
    for snap in snapshots:
        archive = _snapshot_archive(snap)
        parts.append(
            f"<h3>Snapshot <code>{xml_escape(str(snap.get('id')))}</code></h3>"
            "<table><tr><th>Slot</th><th>Head-to-head</th>"
            "<th>Archived geomean</th><th>Cells</th>"
            "<th>Quarantine reason</th></tr>"
        )
        for slot in sorted(archive):
            entry = archive[slot]
            geo = "n/a"
            cells_txt = "n/a"
            reasons = ""
            if isinstance(entry, dict):
                for key in ("warm", "cold"):
                    summary = entry.get(key)
                    if isinstance(summary, dict) and summary.get(
                            "geomean_ratio"):
                        geo = (f"{key}: "
                               f"{fmt_ratio(summary.get('geomean_ratio'))}")
                        cells_txt = (
                            f"{summary.get('resolved_cells')}/"
                            f"{summary.get('total_cells')}")
                        break
                nofib = entry.get("nofib_summary")
                if (geo == "n/a" and isinstance(nofib, dict)
                        and nofib.get("geomean_ratio")):
                    geo = fmt_ratio(nofib.get("geomean_ratio"))
                    cells_txt = (f"{nofib.get('passed')}/"
                                 f"{nofib.get('total')}")
                reasons = "; ".join(
                    str(r) for r in entry.get("reasons", []) or [])
            parts.append(
                "<tr>"
                f"<td>{xml_escape(str(slot))}</td>"
                f"<td class='num'>{xml_escape(QUARANTINE_TEXT)}</td>"
                f"<td class='num'>{xml_escape(str(geo))}</td>"
                f"<td class='num'>{xml_escape(str(cells_txt))}</td>"
                f"<td>{xml_escape(str(reasons))}</td>"
                "</tr>"
            )
        parts.append("</table>")
    return "\n".join(parts)


def render_multibackend_table_html(history: dict) -> str:
    """Matched-cells head-to-head comparison table (HTML).

    Non-JVM rows without canonical ``accept`` provenance render
    ``QUARANTINE_TEXT`` (INV-TEST-004) — never synthetic ratios.
    """
    snap = _latest_multibackend_snapshot(history)
    if snap is None:
        return ""
    render_snap = _snapshots_for_render({"snapshots": [snap]})
    render_cells = (render_snap[0].get("cells", {}) or {}
                    if render_snap else {})
    head = matched_head_to_head(render_cells)
    mb_snapshots = [s for s in history.get("snapshots", []) or []
                    if isinstance(s, dict)]
    mb_latest = mb_snapshots[-1] if mb_snapshots else {}
    mb_latest_cells = (_sanitized_render_cells(mb_latest)
                       if isinstance(mb_latest, dict) else {})
    mb_carried = carried_backend_sources(mb_snapshots)
    mb_cohort = commit_cohort_status(history, mb_latest_cells, mb_carried)
    mb_pill = render_cohort_pill_html(mb_cohort)
    mb_acct, _ = cohort_coverage_accounting(
        history, mb_latest_cells, mb_carried)
    quarantined_only = [
        backend for backend in NON_JVM_PROVENANCE_BACKENDS
        if backend not in head
        and not backend_has_canonical_accept(snap, backend)
    ]
    carried_gap_backends = [
        backend for backend in _CARRYFORWARD_BACKENDS
        if backend not in head
        and backend_has_canonical_accept(snap, backend)
    ]
    if not head and not quarantined_only and not carried_gap_backends:
        return ""
    order = [b for b in ("temurin", "graalvm", "clr_net10",
                         "clr_nativeaot", "llvm_phaseb",
                         "wasmgc_wasmtime47") if b in head]
    order += [b for b in head if b not in order]
    rows = []
    for backend in order:
        stats = head[backend]
        label = BACKENDS.get(backend, {}).get("label", backend)
        family = BACKENDS.get(backend, {}).get("family", "")
        overall = stats["overall_geomean"]
        matched = stats["matched_geomean"]
        acct = mb_acct.get(backend, {})
        acct_tip = ""
        if isinstance(acct, dict) and acct.get("eligible"):
            acct_tip = (
                f" title=\"{xml_escape(label)}: "
                f"{acct['resolved']}/{acct['eligible']} warm-eligible; "
                f"{xml_escape(_missing_reason_summary(acct['missing']))}\"")
        rows.append(
            f"<tr data-backend='{xml_escape(backend)}' "
            f"data-family='{xml_escape(family)}'>"
            f"<td>{xml_escape(label)}</td>"
            f"<td class='num'>{fmt_ratio(overall)}</td>"
            f"<td class='num'>{fmt_ratio(matched)}</td>"
            f"<td class='num'>{stats['matched_cells']}</td>"
            f"<td class='num'{acct_tip}>{stats['resolved_cells']}</td></tr>"
        )
    for backend in carried_gap_backends:
        _, gaps = _backend_cell_coverage(render_cells, backend)
        label = BACKENDS.get(backend, {}).get("label", backend)
        short_label = _CARRYFORWARD_SHORT_LABELS.get(backend, label)
        family = BACKENDS.get(backend, {}).get("family", "")
        rows.append(
            f"<tr data-backend='{xml_escape(backend)}' "
            f"data-family='{xml_escape(family)}'>"
            f"<td>{xml_escape(short_label)}</td>"
            f"<td class='num'>n/a (0 resolved \u00b7 "
            f"{gaps} gap{'s' if gaps != 1 else ''})</td>"
            f"<td class='num'>n/a</td>"
            f"<td class='num'>0</td>"
            f"<td class='num'>0</td></tr>"
        )
    for backend in quarantined_only:
        label = _QUARANTINE_BACKEND_LABELS.get(backend, backend)
        family = BACKENDS.get(backend, {}).get("family", "")
        rows.append(
            f"<tr data-backend='{xml_escape(backend)}' "
            f"data-family='{xml_escape(family)}'>"
            f"<td>{xml_escape(label)}</td>"
            f"<td class='num'>{xml_escape(QUARANTINE_TEXT)}</td>"
            f"<td class='num'>{xml_escape(QUARANTINE_TEXT)}</td>"
            f"<td class='num'>0</td>"
            f"<td class='num'>0</td></tr>"
        )
    matched_cells = (
        next(iter(head.values()))["matched_cells"] if head else 0)
    snapshots_all = [s for s in history.get("snapshots", []) or []
                     if isinstance(s, dict)]
    true_latest = snapshots_all[-1] if snapshots_all else None
    carried_note = ""
    if (isinstance(true_latest, dict)
            and str(true_latest.get("id")) != str(snap.get("id"))):
        carried_note = (
            f"<p class=\"legend\">Latest snapshot "
            f"<code>{xml_escape(str(true_latest.get('id')))}</code> has no "
            f"verified backend data; showing the most recent canonical "
            f"snapshot <code>{xml_escape(str(snap.get('id')))}</code> "
            f"(carried forward).</p>"
        )
    table = (
        "<h2>5 · Matched-cells head-to-head "
        "(shared 1.00x native baseline)</h2>"
        + (f'<p class="legend">Commit cohort: {mb_pill}</p>'
           if mb_pill else "")
        + f"{carried_note}"
        f"<p>Snapshot <code>{xml_escape(str(snap.get('id')))}</code>: each "
        f"backend's geomean over the exact intersection of "
        f"{matched_cells} cells resolved on every backend below "
        f"(log10(Target/Native) == 0.0 is parity). Null/unresolved cells "
        "are skipped.</p>"
        "<table><tr><th>Backend</th><th>Overall geomean</th>"
        "<th>Matched geomean</th><th>Matched cells</th>"
        "<th>Resolved cells</th></tr>"
        + "".join(rows) + "</table>"
    )
    quarantine_html = render_quarantine_archive_html(history)
    if quarantine_html:
        return table + "\n" + quarantine_html
    return table


def render_multibackend_filter_pills_html(history: dict) -> str:
    """Interactive backend-family filter checkboxes for the primary trend SVG."""
    if not history_has_multibackend(history):
        return ""
    return (
        '<div class="backend-filters" role="group" '
        'aria-label="Backend family filter">'
        '<label><input type="checkbox" data-filter-family="jvm" checked> '
        'JVM (Temurin / GraalVM)</label>'
        '<label><input type="checkbox" data-filter-family="clr" checked> '
        'CLR (CoreCLR 10 / R2R / NativeAOT)</label>'
        '<label><input type="checkbox" data-filter-family="llvm" checked> '
        'LLVM Phase B</label>'
        '<label><input type="checkbox" data-filter-family="wasm" checked> '
        'WasmGC (Wasmtime 47)</label>'
        '<label><input type="checkbox" data-filter-family="all" checked> '
        'All Backends</label>'
        '</div>'
        '<script>(function(){'
        'function setFamily(family, visible){'
        'document.querySelectorAll("[data-family=\\""+family+"\\"]")'
        '.forEach(function(el){el.style.display=visible?"":"none";});}'
        'var boxes=document.querySelectorAll(".backend-filters input");'
        'boxes.forEach(function(box){box.addEventListener("change",function(){'
        'var family=box.getAttribute("data-filter-family");'
        'if(family==="all"){boxes.forEach(function(other){'
        'if(other!==box){other.checked=box.checked;}});'
        '["jvm","clr","llvm","wasm"].forEach(function(f){setFamily(f,box.checked);});}'
        'else{setFamily(family,box.checked);}});});})();</script>'
    )


def _multibackend_legend_swatches_html(history: dict) -> str:
    """Extra legend swatches for active multi-backend series on svg_trend.

    Swatches are solid color keys (warm/cold rides in the label text):
    connecting-segment dash now encodes coverage honesty (solid iff
    both endpoints are full-coverage), never the warm/cold distinction.
    """
    if not history_has_multibackend(history):
        return ""
    snapshots = history.get("snapshots", [])
    items: list[str] = []
    for summary_key, backend, label, _dashed in _MULTIBACKEND_TREND_SERIES:
        if summary_key in ("suite_warm", "suite_cold"):
            continue
        if not any(isinstance(
                _multibackend_series_value(s, summary_key), float)
                for s in snapshots):
            continue
        color = BACKENDS[backend]["color"]
        swatch = (f'<span class="swatch" style="background:{color}"></span>')
        items.append(f"{swatch}{xml_escape(label)}")
    return (" " + " ".join(items)) if items else ""


def _dumbbell_multibackend_swatches_html(
        cells: dict, carried: dict | None = None) -> str:
    """Extra legend swatches for active non-Temurin warm markers on Chart 2.

    Backends with paired cells keep the solid ``●`` swatch; backends
    with only explicit gap records get a hollow ``○`` swatch. Both
    annotate their gap counts (``N gap(s)``) so the 39/39 accounting is
    visible in the Section 2 summary without opening every tooltip.
    Carried-forward backends additionally name their source snapshot
    and coverage (``LLVM BC ● · 14/39 (carried from <snap_id>)``).
    """
    if not isinstance(cells, dict):
        return ""
    items: list[str] = []
    for backend, _ in _DUMBBELL_EXTRA_BACKENDS:
        key = f"{backend}_warm_ratio"
        paired = sum(
            1
            for e in cells.values()
            if isinstance(e, dict)
            and isinstance(e.get(key), (int, float))
            and not isinstance(e.get(key), bool)
            and math.isfinite(e.get(key))
            and e.get(key) > 0
        )
        gaps = sum(
            1
            for e in cells.values()
            if isinstance(e, dict)
            and backend_why_not(e, backend) is not None
        )
        if not paired and not gaps:
            continue
        info = BACKENDS[backend]
        carry_info = (carried or {}).get(backend)
        display_label = (
            _CARRYFORWARD_SHORT_LABELS.get(backend, info["label"])
            if carry_info is not None else f"{info['label']} warm"
        )
        if paired:
            swatch = (
                f'<span class="swatch" '
                f'style="background:{info["color"]}"></span>'
                f'{xml_escape(display_label)} ●'
            )
        else:
            swatch = (
                f'<span class="swatch" '
                f'style="border:2px solid {info["color"]}; '
                f'background:#fff"></span>'
                f'{xml_escape(display_label)} ○'
            )
        if carry_info is not None:
            swatch += (
                f" \u00b7 {carry_info['resolved']}/"
                f"{carry_info['total']} "
                f"(carried from {xml_escape(carry_info['snap_id'])})"
            )
        if gaps:
            swatch += f" ({gaps} gap{'s' if gaps != 1 else ''})"
        items.append(
            f'<span data-backend="{backend}" data-family="{info["family"]}">'
            f"{swatch}</span>"
        )
    return (" " + " ".join(items)) if items else ""


def render_multibackend_html(history: dict) -> str:
    """Matched-cells head-to-head table (trend is unified in Section 1)."""
    if not history_has_multibackend(history):
        return ""
    return render_multibackend_table_html(history)


# Summary column key -> gating backend for the quarantine display.
_BACKEND_COLUMN_BACKEND: dict[str, str] = {
    "clr_net10_warm": "clr_net10",
    "clr_net10_cold": "clr_net10",
    "clr_r2r_cold": "clr_r2r",
    "clr_nativeaot_warm": "clr_nativeaot",
    "clr_nativeaot_cold": "clr_nativeaot",
    "llvm_phaseb_warm": "llvm_phaseb",
    "wasmgc_wasmtime47_warm": "wasmgc_wasmtime47",
}


def _snapshot_archive(snapshot: dict) -> dict:
    archive = snapshot.get("synthetic_kernel_archive")
    return archive if isinstance(archive, dict) else {}


def _archived_backend_without_verified_data(
    snapshot: dict, backend: str
) -> bool:
    """True when *backend* is archived with no verified live summary."""
    archive = _snapshot_archive(snapshot)
    if backend not in archive:
        return False
    keys = _backend_cell_keys(backend)
    cells = snapshot.get("cells", {}) or {}
    for entry in cells.values():
        if not isinstance(entry, dict):
            continue
        if (isinstance(entry.get(keys["warm_ratio"]), (int, float))
                or isinstance(entry.get(keys["cold_ratio"]), (int, float))):
            return False
    return True


# --------------------------------------------------------------------------
# Note [INV-TEST-004 gate]
# ~~~~~~~~~~~~~~~~~~~~~~~
#
# Retroactive quarantine: historical snapshots ingested before the
# provenance gate carry live
# non-JVM (CLR/R2R/NativeAOT/LLVM/WasmGC) cells, summaries, and NoFib
# slots with NO cryptographic same-source ``.hs`` provenance: plain
# floats such as ``tak: 1.44e-06 ms``, ``LLVM Phase B: 0.79x`` or
# ``Wasmtime 47: 0.46x``. They must never render in head-to-head
# ``.hs``-compiler tables. The migration below moves them into
# ``snapshot["synthetic_kernel_archive"]`` (history preserved, live
# claim fields cleared), and every renderer sanitizes unprovenanced
# non-JVM data to ``QUARANTINE_TEXT``. See Note [INV-TEST-004 gate].
# --------------------------------------------------------------------------

# Live summary keys holding comparable non-JVM head-to-head ratios
# (bench warm/cold geomeans plus per-backend NoFib slots). The JVM
# ``nofib_summary`` / ``graal_nofib_summary`` / ``nofib_norm_summary`` /
# ``nofib_slow_summary`` family is Temurin/GraalVM data and is never
# quarantined.
NON_JVM_SUMMARY_KEYS: tuple[str, ...] = (
    "clr_net10_warm",
    "clr_net10_cold",
    "clr_r2r_cold",
    "clr_nativeaot_warm",
    "clr_nativeaot_cold",
    "llvm_phaseb_warm",
    "llvm_phaseb_cold",
    "wasmgc_wasmtime47_warm",
    "wasmgc_wasmtime47_cold",
    "clr_nofib_summary",
    "llvm_phaseb_nofib_summary",
    "wasmgc_nofib_summary",
)

# Per-backend NoFib archive slots (mirrors quarantine_slot_for_nofib).
NON_JVM_NOFIB_SLOTS: dict[str, tuple[str, ...]] = {
    "clr_net10": ("clr_nofib_summary",),
    "clr_r2r": (),
    "clr_nativeaot": (),
    "llvm_phaseb": ("llvm_phaseb_nofib_summary",),
    "wasmgc_wasmtime47": ("wasmgc_nofib_summary",),
}

RETRO_QUARANTINE_REASON = (
    "INV-TEST-004 retroactive quarantine: pre-canonical snapshot "
    "without provenance_mode == 'canonical-hs-pipeline' and a valid "
    "canonical_source_sha256; moved from live head-to-head fields "
    "into synthetic_kernel_archive (never rendered head-to-head)"
)


def _nonjvm_accept_records(snapshot: dict, backend: str) -> list[dict]:
    """``backend_provenance`` verdict records covering *backend*."""
    prov = snapshot.get("backend_provenance")
    if not isinstance(prov, dict):
        return []
    keys: list[str] = [backend, *NON_JVM_NOFIB_SLOTS.get(backend, ())]
    out: list[dict] = []
    for key in keys:
        records = prov.get(key)
        if isinstance(records, list):
            out.extend(r for r in records if isinstance(r, dict))
    return out


def backend_has_canonical_accept(snapshot: dict, backend: str) -> bool:
    """True when *backend* may render live head-to-head numbers.

    Live rendering requires a recorded ``"accept"`` provenance verdict
    (which the ingest gate only issues for
    ``provenance_mode == canonical-hs-pipeline`` with a verified
    ``canonical_source_sha256``, identical argv, byte-identical
    stdout, and a passing seeded canary) or a snapshot-level
    ``provenance`` claim that verifies the same way. Everything else
    — legacy claim-free ingests, incomplete claims, synthetic corpora —
    renders ``QUARANTINE_TEXT``.
    """
    for record in _nonjvm_accept_records(snapshot, backend):
        if record.get("verdict") == "accept":
            return True
    provenance = snapshot.get("provenance")
    if isinstance(provenance, dict):
        keys = _backend_cell_keys(backend)
        cells = snapshot.get("cells") or {}
        cell_ids = [
            cell_id for cell_id, entry in cells.items()
            if isinstance(entry, dict)
            and (isinstance(entry.get(keys["warm_ratio"]), (int, float))
                 or isinstance(entry.get(keys["cold_ratio"]), (int, float)))
        ]
        ok, _ = verify_nonjvm_provenance(provenance, cell_ids)
        if ok:
            return True
    return False


def _sanitized_render_cells(snapshot: dict) -> dict:
    """Snapshot cells with unprovenanced non-JVM ratios stripped.

    Returns a copy: canonical-accept backends keep their live ratios,
    every other non-JVM backend loses its warm/cold ratio/ms/native
    keys so head-to-head tables, matched geomeans, and Chart 2 can only
    render ``QUARANTINE_TEXT`` for them.
    """
    cells = snapshot.get("cells") or {}
    if not isinstance(cells, dict):
        return {}
    strip: list[str] = [
        backend for backend in NON_JVM_PROVENANCE_BACKENDS
        if not backend_has_canonical_accept(snapshot, backend)
    ]
    if not strip:
        return cells
    drop: set[str] = set()
    for backend in strip:
        drop.update(_backend_cell_keys(backend).values())
    out: dict = {}
    for cell_id, entry in cells.items():
        if isinstance(entry, dict) and any(k in entry for k in drop):
            entry = {k: v for k, v in entry.items() if k not in drop}
        out[cell_id] = entry
    return out


def _snapshots_for_render(history: dict) -> list[dict]:
    """Render copies with unprovenanced non-JVM live fields removed.

    Archives, ``backend_provenance`` records, and all JVM data ride
    along untouched so the quarantine section still renders; only live
    non-JVM claim fields (per-cell keys and bench/NoFib summaries) are
    cleared when their backend lacks canonical ``accept`` provenance.
    """
    snapshots = history.get("snapshots", []) or []
    out: list[dict] = []
    for snapshot in snapshots:
        if not isinstance(snapshot, dict):
            out.append(snapshot)
            continue
        render_snapshot = dict(snapshot)
        render_snapshot["cells"] = _sanitized_render_cells(snapshot)
        for key in NON_JVM_SUMMARY_KEYS:
            if key not in render_snapshot:
                continue
            backend = _summary_key_backend(key)
            if (backend is not None
                    and not backend_has_canonical_accept(snapshot, backend)):
                del render_snapshot[key]
        out.append(render_snapshot)
    return out


# Note [B3 Perf Runner Tooling]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# BATCH 134 linearizes the O(N^2) / repeated-scan hot paths in the perf
# runners without touching any INV-TEST-001..004 gate: guard predicates,
# SHA-256 same-source verification, the seeded canary, ratio/geomean
# formulas, CLI flags, and JSON schemas are byte-for-byte preserved.
# The pattern throughout is the same: build an indexed dict/set (or read
# a file) ONCE, then answer every per-cell / per-snapshot / per-backend
# query from the index in O(1). Hot regexes live precompiled at module
# level; no `re.compile` / `re.search` with a pattern string remains on
# any per-cell path.
_SUMMARY_KEY_BACKEND_INDEX: dict[str, str] | None = None


def _summary_key_backend_index() -> dict[str, str]:
    """Precomputed ``summary_key -> backend`` index (built once)."""
    global _SUMMARY_KEY_BACKEND_INDEX
    cached = _SUMMARY_KEY_BACKEND_INDEX
    if cached is None:
        cached = {}
        for backend in NON_JVM_PROVENANCE_BACKENDS:
            cached[f"{backend}_warm"] = backend
            cached[f"{backend}_cold"] = backend
        for backend, slots in NON_JVM_NOFIB_SLOTS.items():
            for slot in slots:
                cached.setdefault(slot, backend)
        _SUMMARY_KEY_BACKEND_INDEX = cached
    return cached


def _summary_key_backend(summary_key: str) -> str | None:
    """Non-JVM backend owning a live summary key, else None."""
    if isinstance(summary_key, str):
        hit = _summary_key_backend_index().get(summary_key)
        if hit is not None:
            return hit
    # Fallback for dynamically extended backends (same linear scan as
    # before so unregistered keys resolve identically).
    for backend in NON_JVM_PROVENANCE_BACKENDS:
        if summary_key in (f"{backend}_warm", f"{backend}_cold"):
            return backend
    for backend, slots in NON_JVM_NOFIB_SLOTS.items():
        if summary_key in slots:
            return backend
    return None


def retroactive_quarantine_snapshot(snapshot: dict) -> dict[str, int]:
    """Quarantine one snapshot's unprovenanced non-JVM live fields.

    Moves per-cell ratios, bench warm/cold summaries, and NoFib slots
    into ``synthetic_kernel_archive`` and deletes the live keys.
    Backends with canonical ``accept`` provenance are left untouched.
    Returns ``{"cells_quarantined": ..., "summaries_quarantined": ...,
    "nofib_quarantined": ...}``.
    """
    stats = {"cells_quarantined": 0, "summaries_quarantined": 0,
             "nofib_quarantined": 0}
    if not isinstance(snapshot, dict):
        return stats
    cells = snapshot.get("cells")
    if not isinstance(cells, dict):
        cells = {}
        snapshot["cells"] = cells
    for backend in NON_JVM_PROVENANCE_BACKENDS:
        if backend_has_canonical_accept(snapshot, backend):
            continue
        keys = _backend_cell_keys(backend)
        warm: dict[str, dict[str, float]] = {}
        cold: dict[str, dict[str, float]] = {}
        for cell_id, entry in cells.items():
            if not isinstance(entry, dict):
                continue
            moved = False
            ratio = entry.get(keys["warm_ratio"])
            if (isinstance(ratio, (int, float))
                    and not isinstance(ratio, bool)
                    and math.isfinite(ratio)):
                warm[cell_id] = {
                    "native_ms": entry.get(keys["warm_native_ms"]) or 0.0,
                    "target_ms": entry.get(keys["warm_ms"]) or 0.0,
                    "ratio": float(ratio),
                }
                moved = True
            cold_ratio = entry.get(keys["cold_ratio"])
            if (isinstance(cold_ratio, (int, float))
                    and not isinstance(cold_ratio, bool)
                    and math.isfinite(cold_ratio)):
                cold[cell_id] = {
                    "native_ms": entry.get(keys["cold_native_ms"]) or 0.0,
                    "target_ms": entry.get(keys["cold_ms"]) or 0.0,
                    "ratio": float(cold_ratio),
                }
                moved = True
            if moved:
                for drop_key in keys.values():
                    entry.pop(drop_key, None)
        had_summary = False
        for summary_key in (f"{backend}_warm", f"{backend}_cold"):
            if isinstance(snapshot.get(summary_key), dict):
                del snapshot[summary_key]
                had_summary = True
                stats["summaries_quarantined"] += 1
        for slot in NON_JVM_NOFIB_SLOTS.get(backend, ()):
            summary = snapshot.get(slot)
            if not isinstance(summary, dict):
                continue
            archive = snapshot.setdefault("synthetic_kernel_archive", {})
            if not isinstance(archive, dict):
                archive = {}
                snapshot["synthetic_kernel_archive"] = archive
            entry = archive.setdefault(slot, {"sources": [], "reasons": []})
            if not isinstance(entry, dict):
                entry = {"sources": [], "reasons": []}
                archive[slot] = entry
            entry["nofib_summary"] = summary
            entry["resolved_cells"] = summary.get("passed")
            entry["total_cells"] = summary.get("total")
            entry.setdefault("sources", []).append(
                f"snapshot:{snapshot.get('id')}")
            if RETRO_QUARANTINE_REASON not in entry.setdefault("reasons", []):
                entry["reasons"].append(RETRO_QUARANTINE_REASON)
            del snapshot[slot]
            stats["nofib_quarantined"] += 1
        if warm or cold or had_summary:
            archive = snapshot.setdefault("synthetic_kernel_archive", {})
            if not isinstance(archive, dict):
                archive = {}
                snapshot["synthetic_kernel_archive"] = archive
            _quarantine_backend_cells(
                archive, backend, warm, cold,
                RETRO_QUARANTINE_REASON,
                f"snapshot:{snapshot.get('id')}",
            )
            stats["cells_quarantined"] += len(set(warm) | set(cold))
    return stats


def retroactive_quarantine_history(history: dict) -> dict[str, int]:
    """Quarantine every snapshot's unprovenanced non-JVM live fields.

    Historical data is preserved verbatim inside
    ``synthetic_kernel_archive``; only the live head-to-head claim
    fields are cleared. Returns aggregate counts plus
    ``snapshots_scanned`` / ``snapshots_quarantined``.
    """
    stats = {"snapshots_scanned": 0, "snapshots_quarantined": 0,
             "cells_quarantined": 0, "summaries_quarantined": 0,
             "nofib_quarantined": 0}
    for snapshot in history.get("snapshots", []) or []:
        if not isinstance(snapshot, dict):
            continue
        stats["snapshots_scanned"] += 1
        before = tuple(stats[k] for k in (
            "cells_quarantined", "summaries_quarantined",
            "nofib_quarantined"))
        single = retroactive_quarantine_snapshot(snapshot)
        for key in single:
            stats[key] += single[key]
        after = tuple(stats[k] for k in (
            "cells_quarantined", "summaries_quarantined",
            "nofib_quarantined"))
        if after != before:
            stats["snapshots_quarantined"] += 1
    return stats


def _archive_slot_lines(slot: str, entry: object) -> list[str]:
    """One archive slot rendered as Markdown bullet lines."""
    if not isinstance(entry, dict):
        return [f"- `{slot}`: {QUARANTINE_TEXT}"]
    lines = [f"- `{slot}`: {QUARANTINE_TEXT}"]
    warm = entry.get("warm") if isinstance(
        entry.get("warm"), dict) else None
    cold = entry.get("cold") if isinstance(
        entry.get("cold"), dict) else None
    nofib = entry.get("nofib_summary") if isinstance(
        entry.get("nofib_summary"), dict) else None
    if warm is not None:
        lines.append(
            f"  - archived warm geomean "
            f"{fmt_ratio(warm.get('geomean_ratio'))} over "
            f"{warm.get('resolved_cells')}/{warm.get('total_cells')} cells "
            f"(non-comparable synthetic kernels)")
    if cold is not None:
        lines.append(
            f"  - archived cold geomean "
            f"{fmt_ratio(cold.get('geomean_ratio'))} over "
            f"{cold.get('resolved_cells')}/{cold.get('total_cells')} cells "
            f"(non-comparable synthetic kernels)")
    if nofib is not None:
        lines.append(
            f"  - archived NoFib {nofib.get('passed')}/{nofib.get('total')} "
            f"passed, geomean {fmt_ratio(nofib.get('geomean_ratio'))} "
            f"(non-comparable synthetic kernels)")
    for reason in entry.get("reasons", []) or []:
        lines.append(f"  - quarantine reason: {reason}")
    return lines


def render_quarantine_archive_markdown(history: dict) -> str:
    """Quarantined synthetic-kernel archive section (Markdown)."""
    snapshots = [s for s in history.get("snapshots", []) or []
                 if isinstance(s, dict) and _snapshot_archive(s)]
    if not snapshots:
        return ""
    out = [f"## {QUARANTINE_SECTION_TITLE}", "",
           "Hand-emitted synthetic kernel corpora are NEVER head-to-head "
           "`.hs`-compiler ratios. They are quarantined here until "
           "`run_canonical_multibackend.py` pairs real canonical `.hs` "
           "cells with identical argv and byte-identical stdout "
           "(INV-TEST-004).", ""]
    for snap in snapshots:
        archive = _snapshot_archive(snap)
        out += [f"### `{snap.get('id')}`", ""]
        for slot in sorted(archive):
            out += _archive_slot_lines(slot, archive[slot])
        out += [""]
    return "\n".join(out)


def _render_quarantine_row_backend_ok(snapshot: dict, backend: str) -> bool:
    """True when *backend*'s live data may render (canonical accept)."""
    return backend_has_canonical_accept(snapshot, backend)


# NoFib scaling table backend columns (``perf_nofib_scaling`` series).
# Every non-native series is gated per backend AND per cell method
# (INV-TEST-004): a cell renders measured ``ms`` only when its
# ``method`` is directly measured evidence (see
# ``_scaling_cell_is_direct``); ratio-projected values
# (``*projection*``, ``perf-history`` single-benchmark ratios, missing
# or unknown methods, synthetic corpora) are refused fail-closed.
# ``clr`` / ``wasmgc`` / ``llvm`` additionally require canonical
# ``accept`` provenance for their backend.
_SCALING_TO_BACKEND: dict[str, str] = {
    "clr": "clr_net10",
    "wasmgc": "wasmgc_wasmtime47",
    "llvm": "llvm_phaseb",
}

# Non-native scaling series: every one of these columns must survive
# the method gate to render measured numbers (JVM Temurin/GraalVM
# included — their ``perf-history`` / ``geomean-ratio-projection``
# cells are projections, not direct multi-speed measurements).
_SCALING_NON_NATIVE_SERIES: tuple[str, ...] = (
    "jvm_temurin",
    "jvm_graalvm",
    "clr",
    "wasmgc",
    "llvm",
)

# Cell ``method`` values that count as directly measured multi-speed
# NoFib evidence (INV-TEST-004). ``native-measured`` is the ``ghc -O2``
# baseline reference; ``direct-measured`` is a real multi-speed run of
# the same ``.hs`` sources on the target backend (which must also carry
# same-source ``canonical_source_sha256`` provenance). Everything else
# is refused fail-closed.
_SCALING_DIRECT_METHODS: frozenset[str] = frozenset(
    {"native-measured", "direct-measured"}
)

# Rendered when zero directly measured multi-speed scaling cells exist
# (ratio-projected series quarantined, never fabricated as measured).
SCALING_QUARANTINE_NOTICE = (
    "No directly measured multi-speed NoFib scaling data yet \u2014 "
    "ratio-projected series quarantined under INV-TEST-004"
)


def _scaling_cell_is_direct(cell: object) -> bool:
    """True when *cell* is directly measured evidence (fail closed).

    Only ``native-measured`` / ``direct-measured`` methods pass, and
    ``direct-measured`` additionally requires a non-empty
    ``canonical_source_sha256`` (``source_sha256`` / ``sha256``
    accepted as aliases). Missing methods, unknown methods, any method
    containing ``"projection"``, and synthetic corpus cells are refused
    (``False``) so they can never render as measured ``ms``.
    """
    if not isinstance(cell, dict):
        return False
    method = cell.get("method")
    if not isinstance(method, str):
        return False
    token = method.strip().lower()
    if "projection" in token:
        return False
    if token not in _SCALING_DIRECT_METHODS:
        return False
    if token == "direct-measured":
        for key in ("canonical_source_sha256", "source_sha256", "sha256"):
            digest = cell.get(key)
            if isinstance(digest, str) and len(digest.strip()) >= 16:
                return True
        return False
    return True


def _scaling_has_direct_cells(scaling_data: dict) -> bool:
    """True when any non-native series holds a directly measured cell."""
    cells = (scaling_data or {}).get("cells", {})
    if not isinstance(cells, dict):
        return False
    for speeds in cells.values():
        if not isinstance(speeds, dict):
            continue
        for backends in speeds.values():
            if not isinstance(backends, dict):
                continue
            for series in _SCALING_NON_NATIVE_SERIES:
                if _scaling_cell_is_direct(backends.get(series)):
                    return True
    return False


def sanitize_scaling_data_for_render(
    snapshot: dict, scaling_data: dict
) -> dict:
    """Scaling dataset with projected/unprovenanced cells cleared.

    A non-native series cell survives only when it is directly measured
    evidence (``_scaling_cell_is_direct``); ``clr`` / ``wasmgc`` /
    ``llvm`` cells additionally require canonical ``accept`` provenance
    for their backend. Every other cell becomes ``None`` so renderers
    emit no synthetic ``ms``/throughput/best-backend claims for it.
    """
    cells = (scaling_data or {}).get("cells", {})
    programs = (scaling_data or {}).get("programs", [])
    if not isinstance(cells, dict):
        return {"programs": programs, "cells": {},
                "meta": (scaling_data or {}).get("meta", {})}
    out_cells: dict = {}
    for program, speeds in cells.items():
        if not isinstance(speeds, dict):
            out_cells[program] = speeds
            continue
        out_speeds: dict = {}
        for speed, backends in speeds.items():
            if not isinstance(backends, dict):
                out_speeds[speed] = backends
                continue
            row = dict(backends)
            for series in _SCALING_NON_NATIVE_SERIES:
                if series not in row:
                    continue
                backend = _SCALING_TO_BACKEND.get(series)
                if (backend is not None
                        and not backend_has_canonical_accept(
                            snapshot, backend)):
                    row[series] = None
                elif not _scaling_cell_is_direct(row.get(series)):
                    row[series] = None
            out_speeds[speed] = row
        out_cells[program] = out_speeds
    return {"programs": programs, "cells": out_cells,
            "meta": (scaling_data or {}).get("meta", {})}


# Markdown column index -> scaling series (mirrors the
# ``render_nofib_scaling_md`` header: program | input_size | Native ms
# | JVM-T ms | JVM-G ms | CLR ms | WasmGC ms | LLVM ms | best).
_SCALING_MD_COLUMN_SERIES: tuple[tuple[int, str], ...] = (
    (4, "jvm_temurin"),
    (5, "jvm_graalvm"),
    (6, "clr"),
    (7, "wasmgc"),
    (8, "llvm"),
)


def quarantine_scaling_md_rows(
    md_text: str, snapshot: dict, scaling_data: dict | None = None
) -> str:
    """Rewrite projected/unprovenanced scaling cells to quarantine text.

    Operates on ``render_nofib_scaling_md`` output: every non-native
    ``ms`` cell of each program row becomes ``QUARANTINE_TEXT`` unless
    its series holds directly measured evidence (``scaling_data`` lookup
    via ``_scaling_cell_is_direct``; ``clr`` / ``wasmgc`` / ``llvm``
    additionally require canonical ``accept`` provenance). Header and
    separator lines pass through untouched. When ``scaling_data`` is
    omitted, all non-native cells are quarantined fail-closed.
    """
    lines = md_text.split("\n")
    current_speed: str | None = None
    cells: dict = {}
    if isinstance(scaling_data, dict) and isinstance(
            scaling_data.get("cells"), dict):
        cells = scaling_data["cells"]
    out: list[str] = []
    for line in lines:
        if line.startswith("### NoFib \u00b7 "):
            current_speed = line.split("### NoFib \u00b7 ", 1)[1].strip()
            out.append(line)
            continue
        if not line.startswith("| "):
            out.append(line)
            continue
        parts = line.split("|")
        if len(parts) != 11:
            out.append(line)
            continue
        second = parts[1].strip()
        if not second or set(second) <= {"-", ":", " "}:
            out.append(line)
            continue
        if second == "program":
            out.append(line)
            continue
        program_cells: dict = {}
        if current_speed is not None and isinstance(
                cells.get(second), dict):
            program_speeds = cells[second]
            if isinstance(program_speeds.get(current_speed), dict):
                program_cells = program_speeds[current_speed]
        for index, series in _SCALING_MD_COLUMN_SERIES:
            quarantined = False
            backend = _SCALING_TO_BACKEND.get(series)
            if (backend is not None
                    and not backend_has_canonical_accept(
                        snapshot, backend)):
                quarantined = True
            elif not _scaling_cell_is_direct(program_cells.get(series)):
                quarantined = True
            if quarantined:
                parts[index] = f" {QUARANTINE_TEXT} "
        out.append("|".join(parts))
    return "\n".join(out)


def render_nofib_scaling_gated_md(
    snapshot: dict, scaling_data: dict
) -> str:
    """Quarantine-gated NoFib scaling section (Markdown).

    With zero directly measured multi-speed cells, renders the honest
    ``SCALING_QUARANTINE_NOTICE`` instead of projected numbers.
    """
    sanitized = sanitize_scaling_data_for_render(snapshot, scaling_data)
    if not _scaling_has_direct_cells(sanitized):
        return (
            "## NoFib input-size / time scaling (fast \u00b7 norm \u00b7 slow)"
            "\n\n"
            f"{SCALING_QUARANTINE_NOTICE}\n"
        )
    return quarantine_scaling_md_rows(
        render_nofib_scaling_md(snapshot, sanitized), snapshot, sanitized)


def render_nofib_scaling_gated_html(
    snapshot: dict, scaling_data: dict
) -> str:
    """Quarantine-gated NoFib scaling section (HTML).

    Sanitized cells drive the render (projected bars/tooltips never
    appear); with zero directly measured cells the honest
    ``SCALING_QUARANTINE_NOTICE`` heads the section while the canonical
    unified view and filter wiring stay intact.
    """
    sanitized = sanitize_scaling_data_for_render(snapshot, scaling_data)
    html = render_nofib_scaling_html(snapshot, sanitized)
    if _scaling_has_direct_cells(sanitized):
        return html
    marker = '<section id="nofib-scaling">'
    notice = (f'<p class="sub">{xml_escape(SCALING_QUARANTINE_NOTICE)}</p>')
    return html.replace(marker, f"{marker}\n{notice}", 1)


def scaling_section_wanted(snapshots: list[dict]) -> bool:
    """True when any snapshot carries live or archived non-JVM NoFib data."""
    for snapshot in snapshots or []:
        if not isinstance(snapshot, dict):
            continue
        if (snapshot.get("clr_nofib_summary")
                or snapshot.get("wasmgc_nofib_summary")
                or snapshot.get("llvm_phaseb_nofib_summary")
                or _snapshot_archive(snapshot)):
            return True
    return False


def render_multibackend_markdown(history: dict) -> str:
    """Backend summary + matched head-to-head tables (Markdown).

    Non-JVM columns/rows without canonical ``accept`` provenance render
    ``QUARANTINE_TEXT`` (INV-TEST-004) — never synthetic ratios.
    """
    if not history_has_multibackend(history):
        return ""
    # Filter on the live ledger (a legacy snapshot still needs its
    # quarantine row) but render from sanitized copies.
    sanitized = {s.get("id"): s for s in _snapshots_for_render(history)
                 if isinstance(s, dict)}
    snapshots = [sanitized[s.get("id")]
                 for s in history.get("snapshots", []) or []
                 if isinstance(s, dict) and snapshot_has_multibackend(s)
                 and s.get("id") in sanitized]
    if not snapshots:
        return ""
    live = {s.get("id"): s for s in history.get("snapshots", []) or []
            if isinstance(s, dict)}
    out = ["## Multi-backend summary (shared 1.00x native baseline)", ""]
    header = ("| Snapshot | Temurin warm | GraalVM warm | CoreCLR 10 warm | "
              "CoreCLR 10 cold | R2R cold | NativeAOT warm | "
              "LLVM Phase B warm | Wasmtime 47 warm |")
    out += [header, "| --- | --- | --- | --- | --- | --- | --- | --- | --- |"]
    for snap in snapshots:
        original = live.get(snap.get("id"), snap)
        cols = [f"`{snap.get('id')}`"]
        for key in ("suite_warm", "graalvm_warm", "clr_net10_warm",
                    "clr_net10_cold", "clr_r2r_cold", "clr_nativeaot_warm",
                    "llvm_phaseb_warm", "wasmgc_wasmtime47_warm"):
            if key == "suite_warm":
                summary = snap.get("suite_summary") or {}
                geo = summary.get("geomean_warm_ratio")
                cells_txt = (f"{summary.get('paired_cells')}/"
                             f"{EXPECTED_BACKEND_CELLS}")
                if geo:
                    cols.append(f"{fmt_ratio(geo)} ({cells_txt})")
                else:
                    cols.append("n/a")
                continue
            backend = _BACKEND_COLUMN_BACKEND.get(key)
            if (backend is not None
                    and not _render_quarantine_row_backend_ok(
                        original, backend)):
                cols.append(QUARANTINE_TEXT)
                continue
            summary = snap.get(key) or {}
            geo = summary.get("geomean_ratio") if isinstance(
                summary, dict) else None
            cells_txt = _multibackend_series_cells(snap, key)
            if geo:
                cols.append(f"{fmt_ratio(geo)} ({cells_txt})")
                continue
            if (backend is not None
                    and _archived_backend_without_verified_data(
                        snap, backend)):
                cols.append(QUARANTINE_TEXT)
            else:
                cols.append("n/a")
        out.append("| " + " | ".join(cols) + " |")
    out += [""]
    latest = snapshots[-1]
    original_latest = live.get(latest.get("id"), latest)
    head = matched_head_to_head(latest.get("cells", {}) or {})
    carried_gap_backends = [
        backend for backend in _CARRYFORWARD_BACKENDS
        if backend not in head
        and _render_quarantine_row_backend_ok(original_latest, backend)
    ]
    if head or carried_gap_backends:
        order = [b for b in ("temurin", "graalvm", "clr_net10",
                             "clr_nativeaot", "llvm_phaseb",
                             "wasmgc_wasmtime47") if b in head]
        order += [b for b in head if b not in order]
        matched_cells = (next(iter(head.values()))["matched_cells"]
                         if head else 0)
        out += [f"## Matched-cells head-to-head (`{latest.get('id')}`)",
                ""]
        history_snaps = [s for s in history.get("snapshots", []) or []
                         if isinstance(s, dict)]
        true_latest = history_snaps[-1] if history_snaps else None
        if (isinstance(true_latest, dict)
                and str(true_latest.get("id")) != str(latest.get("id"))):
            out += [f"_Latest snapshot `{true_latest.get('id')}` has no "
                    f"verified backend data; showing the most recent "
                    f"canonical snapshot `{latest.get('id')}` "
                    f"(carried forward)._",
                    ""]
        out += [f"Each backend's geomean over the exact intersection of "
                f"{matched_cells} cells resolved on every backend below "
                f"(`log10(Target/Native) == 0.0` is parity).", "",
                "| Backend | Overall geomean | Matched geomean | "
                "Matched cells | Resolved cells |",
                "| --- | --- | --- | --- | --- |"]
        for backend in order:
            stats = head[backend]
            label = BACKENDS.get(backend, {}).get("label", backend)
            out.append(
                f"| {label} | {fmt_ratio(stats['overall_geomean'])} | "
                f"{fmt_ratio(stats['matched_geomean'])} | "
                f"{stats['matched_cells']} | {stats['resolved_cells']} |")
        for backend in carried_gap_backends:
            _, gaps = _backend_cell_coverage(
                latest.get("cells", {}) or {}, backend)
            label = BACKENDS.get(backend, {}).get("label", backend)
            short_label = _CARRYFORWARD_SHORT_LABELS.get(backend, label)
            out.append(
                f"| {short_label} | n/a (0 resolved \u00b7 "
                f"{gaps} gap{'s' if gaps != 1 else ''}) | n/a | 0 | 0 |")
        for backend in NON_JVM_PROVENANCE_BACKENDS:
            if backend in head:
                continue
            if _render_quarantine_row_backend_ok(original_latest, backend):
                continue
            label = _QUARANTINE_BACKEND_LABELS.get(backend, backend)
            out.append(
                f"| {label} | {QUARANTINE_TEXT} | {QUARANTINE_TEXT} | "
                f"0 | 0 |")
        out += [""]
    md_snaps = [s for s in history.get("snapshots", []) or []
                if isinstance(s, dict)]
    md_latest_cells = (_sanitized_render_cells(md_snaps[-1])
                       if md_snaps else {})
    md_cells, md_carried = apply_backend_carryforward(md_snaps)
    md_cohort = commit_cohort_status(history, md_cells, md_carried)
    cohort_line = render_cohort_markdown_line(md_cohort)
    if cohort_line:
        out += [cohort_line, ""]
    md_cats, md_series, _ = spider_category_geomeans(md_cells, md_snaps)
    spider_md = render_spider_markdown(md_cats, md_series)
    if spider_md:
        out += [spider_md]
    md_acct, _ = cohort_coverage_accounting(
        history, md_latest_cells, md_carried)
    coverage_md = render_coverage_accounting_markdown(md_acct, md_latest_cells)
    if coverage_md:
        out += [coverage_md]
    quarantine_md = render_quarantine_archive_markdown(history)
    if quarantine_md:
        out += [quarantine_md, ""]
    return "\n".join(out)


def render_html(history: dict) -> str:
    """Render the self-contained perf-dashboard.html."""
    snapshots = history.get("snapshots", [])
    pills_html = render_multibackend_filter_pills_html(history)
    extra_swatches = _multibackend_legend_swatches_html(history)
    nofib_kpi_html = render_nofib_speed_kpi_html(snapshots)
    nofib_compute_aot_html = render_nofib_compute_aot_html(snapshots)
    latest_cells = (_sanitized_render_cells(snapshots[-1])
                    if snapshots and isinstance(snapshots[-1], dict) else {})
    lane98_cells, lane98_carried = apply_backend_carryforward(snapshots)
    lane98_cohort = commit_cohort_status(history, lane98_cells, lane98_carried)
    lane98_pill = render_cohort_pill_html(lane98_cohort)
    lane98_acct, _ = cohort_coverage_accounting(
        history, latest_cells, lane98_carried)
    lane98_cats, lane98_series, _ = spider_category_geomeans(
        lane98_cells, snapshots)
    lane98_spider = svg_spider(
        lane98_cats, lane98_series, lane98_acct, lane98_carried)
    lane98_coverage = render_coverage_accounting_html(
        lane98_acct, latest_cells)
    parts = [
        "<!DOCTYPE html>",
        '<html lang="en"><head><meta charset="utf-8">',
        "<title>Managed/Native Performance Dashboard (log10)</title>",
        f"<style>{_chrome_css()}\n{_HTML_CSS}</style></head><body>"
        "<script>try{var s=null;try{s=localStorage.getItem("
        "'ghc_jvm_theme')}catch(e){}if(s){document.documentElement.setAttribute("
        "'data-theme',s)}}catch(e){}try{if(location.protocol!=='file:')document.documentElement.setAttribute('data-live','1')}catch(e){}</script>",
        _render_cockpit_nav("perf"),
        '<main class="cockpit-page">',
        '<header class="cockpit-header">',
        "<h1>Managed/Native Performance Dashboard</h1>",
        '<p class="sub">All ratio axes are log10(Target/Native): '
        "parity 1x is 0.0, 10x is 1.0, 100x is 2.0. "
        "Hover any mark for exact values.</p>",
        "</header>",
        *([f'<p class="legend">Commit cohort: {lane98_pill}</p>']
          if lane98_pill else []),
        "<h2>1 · Longitudinal geomean trend (log10 y-axis)</h2>",
        *([pills_html] if pills_html else []),
        svg_trend(snapshots),
        '<p class="legend"><span class="swatch" style="background:#0f766e"></span>'
        "Temurin 25 warm"
        '<span class="swatch" style="background:#6b7280"></span>'
        f"Temurin 25 cold{extra_swatches}"
        f"{_nofib_trend_legend_swatches_html(snapshots)} · y-axis: 0x floor, "
        "1x parity (dashed), "
        f"log10 scale above 1x · {xml_escape(_COVERAGE_LEGEND_NOTE)} · "
        f"NoFib denominator: {xml_escape(NOFIB_DENOMINATOR_NOTE)} · "
        "cold series share their backend color (see labels); thin dashed "
        "lines are log-linear trendlines, not coverage</p>",
        *([nofib_kpi_html] if nofib_kpi_html else []),
        *([nofib_compute_aot_html] if nofib_compute_aot_html else []),
        *([
            "<h2>2 · Category performance spider (log10 radial)</h2>",
            lane98_spider,
            '<p class="legend">Per-category geomean ratio vs native GHC. '
            "Rings: 0.5x, 1.0x dashed parity, 2.0x, 5.0x, 10.0x "
            "(log10 radial; closer to the center is faster). Hover any "
            "marker for the exact category geomean and N/M cell coverage. "
            "Gaps mean no resolved data on that backend (never 1.0x).</p>",
            lane98_coverage,
        ] if lane98_spider else []),
    ]
    prov_items = host_provenance_html_items(snapshots)
    if prov_items:
        parts.append(
            '<details class="fold-section">'
            f"<summary>Host provenance ({len(prov_items)} snapshots)</summary>"
            "<h2>Host provenance</h2>"
            "<ul>"
            + "".join(prov_items)
            + "</ul></details>"
        )
    per_wave_html = render_per_wave_html(snapshots)
    if per_wave_html:
        parts.append(per_wave_html)
    if len(snapshots) >= 2:
        old, new = snapshots[0], snapshots[-1]
        old_summary = old.get("suite_summary", {})
        new_summary = new.get("suite_summary", {})
        old_geo = old_summary.get("geomean_warm_ratio")
        new_geo = new_summary.get("geomean_warm_ratio")
        common_txt = ""
        common = common_subset_geomean(
            old.get("cells", {}), new.get("cells", {}), "warm_ratio")
        if common is not None:
            common_txt = (
                f" Common-subset ({common[0]}/{common[0]}, "
                f"apples-to-apples): {fmt_ratio(common[1])} → "
                f"{fmt_ratio(common[2])}."
            )
        if old_geo and new_geo:
            factor = old_geo / new_geo
            parts.append(
                f"<p>Warm-jit JVM/Native geomean ratio: {fmt_ratio(old_geo)} → "
                f"{fmt_ratio(new_geo)} ({factor:.2f}x ratio improvement, "
                f"log10 Δ "
                f"{math.log10(new_geo) - math.log10(old_geo):+.3f}). "
                f"({xml_escape(str(old.get('id')))} @ "
                f"{xml_escape(str(old.get('commit')))} → "
                f"{xml_escape(str(new.get('id')))} @ "
                f"{xml_escape(str(new.get('commit')))}). "
                f"Ratio gain (×) = pre_ratio / post_ratio; JVM time "
                f"speedup (×) = pre_jvm_ms / post_jvm_ms.{common_txt}</p>"
            )
        new_render_cells, carried_sources = apply_backend_carryforward(
            snapshots)
        old_render_cells = _sanitized_render_cells(old)
        dumbbell_swatches = _dumbbell_multibackend_swatches_html(
            new_render_cells, carried_sources
        )
        coverage_legend = (
            ' <span class="swatch" style="background:#0f766e"></span>'
            "● measured"
            ' <span class="swatch" style="border:1.8px solid #6b7280; '
            'background:var(--bg-surface)"></span>'
            "○ failed/blocked (hover for why-not)"
            ' <span class="swatch" style="background:#d1d5db"></span>'
            "· not yet run"
            if _dumbbell_coverage_cols(new_render_cells) else ""
        )
        parts += [
            "<h2>3 · Per-cell warm ratios: pre vs post (log x-axis)</h2>",
            svg_dumbbell(
                old_render_cells, new_render_cells,
                str(old.get("id")), str(new.get("id")),
                carried=carried_sources,
            ),
            '<p class="legend">'
            '<span class="swatch" style="border:2px solid #6b7280; '
            'background:#fff"></span>pre-wave ○ '
            '<span class="swatch" style="background:#0f766e"></span>'
            "Temurin 25 post, improved &gt;5% ● "
            '<span class="swatch" style="background:#6b7280"></span>within ±5% ● '
            '<span class="swatch" style="background:#b91c1c"></span>'
            f"regressed &gt;5% ●{dumbbell_swatches}{coverage_legend}</p>",
        ]
        comp_rows = comparison_rows(old.get("cells", {}), new.get("cells", {}))
        parts += [
            '<details class="per-cell-fold">'
            '<summary style="cursor:pointer;list-style-position:outside;margin:18px 0 8px">'
            '<h2 style="display:inline;margin:0">4 · Per-cell comparison table</h2>'
            f' <span class="sub">({len(comp_rows)} cells — click to expand)</span>'
            "</summary>",
            "<table><tr><th>Cell</th><th>Pre ratio</th><th>Post ratio</th>"
            "<th>Ratio gain (×)</th><th>JVM time speedup (×)</th>"
            "<th>log10 Δ</th></tr>",
        ]
        for row in comp_rows:
            gain = ("%.2fx" % row["ratio_gain"]) if row["ratio_gain"] else "n/a"
            jvm = (
                ("%.2fx" % row["jvm_time_speedup"])
                if row["jvm_time_speedup"]
                else "n/a"
            )
            delta = (
                ("%+.3f" % row["log10_delta"])
                if row["log10_delta"] is not None
                else "n/a"
            )
            parts.append(
                f"<tr><td>{xml_escape(row['cell'])}</td>"
                f"<td class='num'>{fmt_ratio(row['old_ratio'])}</td>"
                f"<td class='num'>{fmt_ratio(row['new_ratio'])}</td>"
                f"<td class='num'>{gain}</td>"
                f"<td class='num'>{jvm}</td>"
                f"<td class='num'>{delta}</td></tr>"
            )
        parts.append("</table></details>")
    if snapshots:
        parts.append(render_tier4_split_html(snapshots[-1]))
    multibackend_html = render_multibackend_html(history)
    if multibackend_html:
        parts.append(multibackend_html)
    nofib_html = render_nofib_unified_html(snapshots)
    if nofib_html:
        parts.append(nofib_html)
    strat_html = render_nofib_stratified_html(snapshots)
    if strat_html:
        parts.append(strat_html)
    if DEFAULT_SCALING_JSON.exists() and scaling_section_wanted(snapshots):
        scaling_html = render_nofib_scaling_gated_html(
            snapshots[-1], load_nofib_scaling_data(DEFAULT_SCALING_JSON)
        )
        if scaling_html:
            parts.append(scaling_html)
    ab_html = render_ab_html(history.get("ab_experiments") or [])
    if ab_html:
        parts.append(ab_html)
    parts += ["</main><script>" + _theme_toggle_js() + "</script>"
                "<script>" + _redact_toggle_js() + "</script>"
                "<script>" + _live_client_js() + "</script>"
                "<script>" + _annotate_client_js() + "</script></body></html>"]
    return "\n".join(parts)


# --------------------------------------------------------------------------
# CLI
# --------------------------------------------------------------------------

_OPT_CELL_KEYS = (
    "ci_lo", "ci_hi", "warm_ci_lo", "warm_ci_hi",
    "cold_ci_lo", "cold_ci_hi", "max_loadavg_1m", "noisy_host",
)

_SIDECAR_CELL_KEYS = (
    "alloc_bytes", "spec_attempts", "spec_successes", "spec_aborts",
    "sp_single_fiber_unbounded",
)


def _carry_optional_cell_keys(
    src: dict, dst: dict
) -> dict:
    """Copy finite/present optional keys (CI bounds, host-noise flags).

    Carries both legacy (``ci_lo``/``ci_hi``) and mode-specific
    (``warm_ci_lo/hi``, ``cold_ci_lo/hi``) bounds so warm/cold splits and
    snapshot round-trips preserve each mode's CI; the merged-cell
    assembly itself stays mode-aware via :py:func:`_carry_mode_ci` and
    :py:func:`_merge_cell_noise`.
    """
    for opt_key in _OPT_CELL_KEYS:
        if opt_key in src:
            dst[opt_key] = src[opt_key]
    for sidecar_key in _SIDECAR_CELL_KEYS:
        if sidecar_key in src:
            dst[sidecar_key] = src[sidecar_key]
    return dst


def _split_bench_map(
    merged: dict[str, dict[str, float]],
) -> tuple[dict[str, dict[str, float]], dict[str, dict[str, float]]]:
    warm: dict[str, dict[str, float]] = {}
    cold: dict[str, dict[str, float]] = {}
    for cell_id, entry in merged.items():
        if "ratio" in entry:
            warm[cell_id] = _carry_optional_cell_keys(entry, {
                "native_ms": entry["native_ms"],
                "jvm_ms": entry["jvm_ms"],
                "ratio": entry["ratio"],
            })
        if "cold_ratio" in entry:
            cold[cell_id] = _carry_optional_cell_keys(entry, {
                "native_ms": entry.get("native_cold_ms", entry.get("native_ms", 0.0)),
                "jvm_ms": entry.get("jvm_cold_ms", entry.get("jvm_ms", 0.0)),
                "ratio": entry["cold_ratio"],
            })
    return warm, cold


def _snapshot_warm_cold(snapshot: dict) -> tuple[dict, dict]:
    warm: dict[str, dict[str, float]] = {}
    cold: dict[str, dict[str, float]] = {}
    for cell_id, entry in (snapshot.get("cells") or {}).items():
        if isinstance(entry.get("warm_ratio"), (int, float)):
            warm[cell_id] = _carry_optional_cell_keys(entry, {
                "native_ms": entry.get("native_warm_ms") or 0.0,
                "jvm_ms": entry.get("jvm_warm_ms") or 0.0,
                "ratio": float(entry["warm_ratio"]),
            })
        if isinstance(entry.get("cold_ratio"), (int, float)):
            cold_entry = {
                "native_ms": entry.get("native_cold_ms") or 0.0,
                "jvm_ms": entry.get("jvm_cold_ms") or 0.0,
                "ratio": float(entry["cold_ratio"]),
            }
            for opt_key in _OPT_CELL_KEYS:
                if opt_key in ("ci_lo", "ci_hi"):
                    continue
                if opt_key in entry:
                    cold_entry[opt_key] = entry[opt_key]
            # Legacy ci_lo/ci_hi hold the warm CI whenever warm is present,
            # so fall back to them only for cold-only legacy entries that
            # predate the split (no "cold_ci_lo" key and no warm ratio).
            if "cold_ci_lo" not in entry and entry.get("warm_ratio") is None:
                if "ci_lo" in entry:
                    cold_entry["ci_lo"] = entry["ci_lo"]
                if "ci_hi" in entry:
                    cold_entry["ci_hi"] = entry["ci_hi"]
            # Sidecar telemetry is mode-agnostic: keep it on re-ingest so
            # allocation/speculation guards survive snapshot round-trips.
            for sidecar_key in _SIDECAR_CELL_KEYS:
                if sidecar_key in entry:
                    cold_entry[sidecar_key] = entry[sidecar_key]
            cold[cell_id] = cold_entry
    return warm, cold


def _split_backend_map(
    merged: dict[str, dict[str, float]],
) -> tuple[dict[str, dict[str, float]], dict[str, dict[str, float]]]:
    """Split a :func:`backend_cells_to_map` output into warm/cold maps."""
    warm: dict[str, dict[str, float]] = {}
    cold: dict[str, dict[str, float]] = {}
    for cell_id, entry in merged.items():
        if "ratio" in entry:
            warm[cell_id] = {
                "native_ms": entry["native_ms"],
                "target_ms": entry["target_ms"],
                "ratio": entry["ratio"],
            }
        if "cold_ratio" in entry:
            cold[cell_id] = {
                "native_ms": entry.get(
                    "native_cold_ms", entry.get("native_ms", 0.0)),
                "target_ms": entry.get(
                    "target_cold_ms", entry.get("target_ms", 0.0)),
                "ratio": entry["cold_ratio"],
            }
    return warm, cold


def _snapshot_backend_warm_cold(
    snapshot: dict, backend: str
) -> tuple[dict, dict]:
    """Existing per-backend warm/cold maps from a snapshot's cell entries."""
    keys = _backend_cell_keys(backend)
    warm: dict = {}
    cold: dict = {}
    for cell_id, entry in (snapshot.get("cells") or {}).items():
        if not isinstance(entry, dict):
            continue
        if isinstance(entry.get(keys["warm_ratio"]), (int, float)):
            warm[cell_id] = {
                "native_ms": entry.get(keys["warm_native_ms"]) or 0.0,
                "target_ms": entry.get(keys["warm_ms"]) or 0.0,
                "ratio": float(entry[keys["warm_ratio"]]),
            }
        if isinstance(entry.get(keys["cold_ratio"]), (int, float)):
            cold[cell_id] = {
                "native_ms": entry.get(keys["cold_native_ms"]) or 0.0,
                "target_ms": entry.get(keys["cold_ms"]) or 0.0,
                "ratio": float(entry[keys["cold_ratio"]]),
            }
    return warm, cold


def _ensure_backend_cell_entry(cells: dict, cell_id: str) -> dict:
    """Skeleton cell entry carrying legacy null defaults + backend slots."""
    entry = cells.get(cell_id)
    if not isinstance(entry, dict):
        entry = {
            "native_warm_ms": None,
            "jvm_warm_ms": None,
            "warm_ratio": None,
            "log10_warm_ratio": None,
            "native_cold_ms": None,
            "jvm_cold_ms": None,
            "cold_ratio": None,
            "ci_lo": None,
            "ci_hi": None,
            "warm_ci_lo": None,
            "warm_ci_hi": None,
            "cold_ci_lo": None,
            "cold_ci_hi": None,
            "max_loadavg_1m": None,
            "noisy_host": False,
            "alloc_bytes": None,
            "spec_attempts": None,
            "spec_successes": None,
            "spec_aborts": None,
            "sp_single_fiber_unbounded": None,
        }
        cells[cell_id] = entry
    return entry


def _apply_backend_cells(
    cells: dict, backend: str,
    warm: dict[str, dict[str, float]],
    cold: dict[str, dict[str, float]],
    failed: dict[str, set[str]],
    failure_details: dict[str, dict[str, dict[str, str]]] | None = None,
    whynot: dict[str, dict[str, str]] | None = None,
) -> None:
    """Merge one backend's warm/cold maps into snapshot cell entries.

    Failed/unresolved cells clear their backend keys (mirroring the JVM
    re-ingest invalidation); accepted cells set ratio/target/native keys.
    ``log10`` parity math never sees ``None``: ratios stay ``None`` when
    unresolved so SVG polylines skip those points.

    When *failure_details* (from :func:`backend_failure_records`) or
    *whynot* (from canonical receipt ingest) is given, each still-failing
    cell records ``entry["backend_failures"][backend] = {"status", "reason"}``
    and canonical receipts also mirror into ``entry[f"{backend}_why_not"]``.
    A cell repaired by a passing warm measurement drops both stale records.
    """
    keys = _backend_cell_keys(backend)
    why_key = f"{backend}_why_not"
    details = failure_details or {}
    for cell_id in failed.get("warm", set()):
        entry = _ensure_backend_cell_entry(cells, cell_id)
        entry[keys["warm_ratio"]] = None
        entry[keys["warm_ms"]] = None
        entry[keys["warm_native_ms"]] = None
        info = details.get("warm", {}).get(cell_id)
        if info is None and whynot is not None:
            info = whynot.get(cell_id)
        if info is not None:
            rec = {
                "status": str(info.get("status", "failed")),
                "reason": str(info.get("reason", "")),
            }
            slot = entry.get("backend_failures")
            if not isinstance(slot, dict):
                slot = {}
                entry["backend_failures"] = slot
            slot[backend] = dict(rec)
            if whynot is not None and cell_id in whynot:
                entry[why_key] = dict(rec)
    for cell_id in failed.get("cold", set()):
        entry = _ensure_backend_cell_entry(cells, cell_id)
        entry[keys["cold_ratio"]] = None
        entry[keys["cold_ms"]] = None
        entry[keys["cold_native_ms"]] = None
        info = details.get("cold", {}).get(cell_id)
        if info is None and whynot is not None:
            info = whynot.get(cell_id)
        if info is not None:
            rec = {
                "status": str(info.get("status", "failed")),
                "reason": str(info.get("reason", "")),
            }
            slot = entry.get("backend_failures")
            if not isinstance(slot, dict):
                slot = {}
                entry["backend_failures"] = slot
            slot[backend] = dict(rec)
            if whynot is not None and cell_id in whynot:
                entry[why_key] = dict(rec)
    for cell_id, mapped in warm.items():
        entry = _ensure_backend_cell_entry(cells, cell_id)
        entry[keys["warm_ratio"]] = float(mapped["ratio"])
        entry[keys["warm_ms"]] = float(mapped["target_ms"])
        entry[keys["warm_native_ms"]] = float(mapped["native_ms"])
        slot = entry.get("backend_failures")
        if isinstance(slot, dict) and backend in slot:
            del slot[backend]
            if not slot:
                del entry["backend_failures"]
        entry.pop(why_key, None)
    for cell_id, mapped in cold.items():
        entry = _ensure_backend_cell_entry(cells, cell_id)
        entry[keys["cold_ratio"]] = float(mapped["ratio"])
        entry[keys["cold_ms"]] = float(mapped["target_ms"])
        entry[keys["cold_native_ms"]] = float(mapped["native_ms"])
        entry.pop(why_key, None)


def _store_backend_summaries(
    snapshot: dict, backend: str,
    warm: dict[str, dict[str, float]],
    cold: dict[str, dict[str, float]],
    total_cells: int = EXPECTED_BACKEND_CELLS,
) -> None:
    """Record ``{backend}_warm`` / ``{backend}_cold`` summary metrics."""
    summary = build_backend_summary(warm, cold, total_cells=total_cells)
    if backend == "graalvm":
        warm_key, cold_key = "graalvm_warm", "graalvm_cold"
    elif backend == "clr_net10":
        warm_key, cold_key = "clr_net10_warm", "clr_net10_cold"
    elif backend == "clr_r2r":
        # R2R is cold-only (AOT-compiled images have no warm JIT series);
        # record the cold summary under the required ``clr_r2r_cold`` key.
        snapshot["clr_r2r_cold"] = summary["cold"]
        return
    elif backend == "clr_nativeaot":
        warm_key, cold_key = "clr_nativeaot_warm", "clr_nativeaot_cold"
    elif backend == "llvm_phaseb":
        warm_key, cold_key = "llvm_phaseb_warm", "llvm_phaseb_cold"
    elif backend == "wasmgc_wasmtime47":
        warm_key, cold_key = "wasmgc_wasmtime47_warm", "wasmgc_wasmtime47_cold"
    else:
        warm_key, cold_key = f"{backend}_warm", f"{backend}_cold"
    snapshot[warm_key] = summary["warm"]
    snapshot[cold_key] = summary["cold"]


def _current_commit_short() -> str:
    import subprocess

    try:
        proc = subprocess.run(
            ["git", "rev-parse", "--short", "HEAD"],
            capture_output=True,
            text=True,
            timeout=10,
            cwd=str(ROOT),
        )
    except (OSError, subprocess.SubprocessError):
        return "unknown"
    sha = proc.stdout.strip()
    return sha if sha else "unknown"


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Maintain the log10 JVM/Native perf history and render the dashboard."
    )
    parser.add_argument("--history", type=Path, default=DEFAULT_HISTORY)
    parser.add_argument("--md-out", type=Path, default=DEFAULT_MD_OUT)
    parser.add_argument("--html-out", type=Path, default=DEFAULT_HTML_OUT)
    parser.add_argument("--ingest-baseline-md", type=Path, default=None)
    parser.add_argument("--ingest-bench-json", type=Path, action="append", default=[])
    parser.add_argument("--ingest-nofib-json", type=Path, default=None)
    parser.add_argument("--ingest-graal-nofib-json", type=Path, default=None)
    parser.add_argument("--ingest-nofib-norm-json", type=Path, default=None,
                        help="ingest Temurin norm-speed NoFib JSON into "
                        "snapshot['nofib_norm_summary']")
    parser.add_argument("--ingest-nofib-slow-json", type=Path, default=None,
                        help="ingest Temurin slow-speed NoFib JSON into "
                        "snapshot['nofib_slow_summary']")
    parser.add_argument("--ingest-graal-nofib-norm-json", type=Path,
                        default=None,
                        help="ingest GraalVM norm-speed NoFib JSON into "
                        "snapshot['graal_nofib_norm_summary']")
    parser.add_argument("--ingest-graal-nofib-slow-json", type=Path,
                        default=None,
                        help="ingest GraalVM slow-speed NoFib JSON into "
                        "snapshot['graal_nofib_slow_summary']")
    parser.add_argument("--ingest-clr-bench-json", type=Path, action="append",
                        default=[],
                        help="ingest CoreCLR 10 (RyuJIT) campaign JSON "
                        "(runtime clr/clr_net10); merges per-cell "
                        "clr_net10/clr_r2r ratios without touching JVM cells")
    parser.add_argument("--ingest-clr-aot-bench-json", type=Path,
                        action="append", default=[],
                        help="ingest NativeAOT campaign JSON "
                        "(runtime clr_nativeaot/nativeaot); merges per-cell "
                        "clr_nativeaot ratios without touching JVM cells")
    parser.add_argument("--ingest-clr-nofib-json", type=Path, default=None,
                        help="ingest CoreCLR NoFib JSON into "
                        "snapshot['clr_nofib_summary']")
    parser.add_argument("--ingest-llvm-bench-json", type=Path, action="append",
                        default=[],
                        help="ingest LLVM Phase B campaign JSON "
                        "(runtime llvm_phaseb/llvm); merges per-cell "
                        "llvm_phaseb ratios without touching JVM cells")
    parser.add_argument("--ingest-llvm-nofib-json", type=Path, default=None,
                        help="ingest LLVM Phase B NoFib JSON into "
                        "snapshot['llvm_phaseb_nofib_summary']")
    parser.add_argument("--ingest-wasm-bench-json", type=Path, action="append",
                        default=[],
                        help="ingest WasmGC (Wasmtime 47) campaign JSON "
                        "(runtime wasmgc_wasmtime47/wasmgc/wasmtime); merges "
                        "per-cell wasmgc_wasmtime47 ratios without touching "
                        "JVM cells")
    parser.add_argument("--ingest-wasm-nofib-json", type=Path, default=None,
                        help="ingest WasmGC (Wasmtime 47) NoFib JSON into "
                        "snapshot['wasmgc_nofib_summary']")
    parser.add_argument("--allow-partial-tier", action="store_true", default=False,
                        help="allow longitudinal --ingest-bench-json with a "
                        "partial --tier 1,2,3 summary (default rejects: "
                        "longitudinal snapshots require --tier all so "
                        "Tier-4 cells stay paired)")
    parser.add_argument("--allow-partial-backend-cells", action="store_true",
                        default=False,
                        help="allow non-JVM backend ingests (CoreCLR/LLVM) "
                        "with fewer than 39 resolved cells; without this "
                        "flag partial backend subsets are rejected")
    parser.add_argument("--claim-target", action="append", default=[],
                        metavar="CELL[:MIN_DROP_PCT]",
                        help="named sentinel cell that must improve vs the reference "
                        "snapshot, as <cell>[:<min_drop_pct>] where the default "
                        "min_drop_pct is 15.0 (e.g. nqueens:default:15 or "
                        "nqueens:20 or bytearray-compare-copy:eq)")
    parser.add_argument("--min-geomean-drop-pct", type=float, default=None,
                        help="minimum paired warm — or cold if warm is empty — "
                        "geomean ratio drop %% vs the reference snapshot "
                        "(e.g. 3.0)")
    parser.add_argument("--max-warm-geomean-regression-pct", type=float,
                        default=None,
                        help="max allowed paired warm geomean ratio "
                        "increase %% vs the reference snapshot; defaults "
                        "to 2.0 on longitudinal post-wave* snapshots")
    parser.add_argument("--max-cold-geomean-regression-pct", type=float,
                        default=None,
                        help="max allowed paired cold geomean ratio "
                        "increase %% vs the reference snapshot; defaults "
                        "to 5.0 on longitudinal post-wave* snapshots")
    parser.add_argument("--max-cell-regression-pct", type=float,
                        default=None,
                        help="max allowed individual paired warm cell "
                        "regression %% for cells with baseline "
                        "jvm_warm_ms >= 5.0; defaults to 25.0 on "
                        "longitudinal post-wave* snapshots")
    parser.add_argument("--allow-cell-regression", action="append",
                        default=[], metavar="CELL",
                        help="exempt a named cell such as tak:default "
                        "from --max-cell-regression-pct")
    parser.add_argument("--baseline-snapshot", default=None,
                        help="optional reference snapshot id to evaluate "
                        "--claim-target / --min-geomean-drop-pct against; "
                        "defaults to the latest prior snapshot in "
                        "history[\"snapshots\"] with id != --id, preferring the "
                        "latest prior snapshot on the same host if available, "
                        "else the latest prior snapshot")
    parser.add_argument("--allow-plumbing-stage", action="store_true", default=False,
                        help="explicit supervisor override for non-moving "
                        "plumbing/staging snapshots; records "
                        "\"plumbing_stage\": True in snapshot[\"method\"]")
    parser.add_argument("--allow-cross-host", action="store_true", default=False,
                        help="explicit override allowing cross-host longitudinal "
                        "wave or NoFib ingestion; default refuses mixing e.g. "
                        "aarch64-darwin-4 into the aarch64-darwin-3 "
                        "longitudinal wave series")
    parser.add_argument("--allow-native-rebaseline", action="store_true",
                        default=False,
                        help="explicit override allowing >10%% native_*_ms "
                        "denominator shift across paired cells when "
                        "intentionally refreshing the native reference")
    parser.add_argument("--nofib-into", default=None)
    parser.add_argument("--id", default=None)
    parser.add_argument("--commit", default=None)
    parser.add_argument("--label", default=None)
    parser.add_argument("--timestamp", default=None)
    parser.add_argument("--ingest-ab", action="append", default=[],
                        help="A/B experiment id to ingest (upserts into "
                        "history['ab_experiments'] by id; repeatable).")
    parser.add_argument("--ab-label", default=None)
    parser.add_argument("--ab-commit", default=None)
    parser.add_argument("--ab-verdict", default=None,
                        choices=list(AB_VERDICTS))
    parser.add_argument("--ab-notes", default=None)
    parser.add_argument("--ab-reconsider-when", default=None,
                        help="concrete architectural trigger for when to "
                        "reconsider this A/B experiment (overrides "
                        "AB_RECONSIDER_TRIGGERS for --ingest-ab)")
    parser.add_argument("--ab-timestamp", default=None)
    parser.add_argument("--ab-base-temurin-warm", type=Path, default=None)
    parser.add_argument("--ab-exp-temurin-warm", type=Path, default=None)
    parser.add_argument("--ab-base-graal-warm", type=Path, default=None)
    parser.add_argument("--ab-exp-graal-warm", type=Path, default=None)
    parser.add_argument("--ab-base-temurin-nofib", type=Path, default=None)
    parser.add_argument("--ab-exp-temurin-nofib", type=Path, default=None)
    parser.add_argument("--ab-base-graal-nofib", type=Path, default=None)
    parser.add_argument("--ab-exp-graal-nofib", type=Path, default=None)
    parser.add_argument("--ab-shared-native", action="store_true", default=False,
                        help="assert both A/B arms share the exact same native "
                        "denominator (e.g. the experiment arm reused the base "
                        "native baseline via --reuse-native-from); records "
                        "shared_native=true on every ingested metric")
    parser.add_argument("--check-stale-ab", action="store_true", default=False,
                        help="list ab_experiments[] entries whose watched "
                        "CompilerEpoch components advanced past their "
                        "compiler_epoch (stale-needs-reeval); read-only, "
                        "never mutates the history ledger")
    parser.add_argument("--render", action="store_true")
    parser.add_argument(
        "--retroactive-quarantine",
        action="store_true",
        help="move every unprovenanced non-JVM cell/summary/NoFib slot "
             "across all snapshots into synthetic_kernel_archive "
             "(INV-TEST-004 retroactive quarantine), then save",
    )
    return parser


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    history = load_history(args.history)
    did_ingest = False

    if args.retroactive_quarantine:
        stats = retroactive_quarantine_history(history)
        save_history(args.history, history)
        print(
            "perf_dashboard: retroactive quarantine: "
            f"{stats['snapshots_quarantined']}/"
            f"{stats['snapshots_scanned']} snapshots quarantined, "
            f"{stats['cells_quarantined']} cells, "
            f"{stats['summaries_quarantined']} summaries, "
            f"{stats['nofib_quarantined']} nofib slots moved to "
            "synthetic_kernel_archive"
        )
        did_ingest = True

    if args.check_stale_ab:
        current = compute_compiler_epoch()
        stale = stale_ab_experiments(history, current)
        print("perf_dashboard: CompilerEpoch")
        for component in sorted(current):
            print(f"  {component}: {current[component]}")
        for item in stale:
            triggers = ", ".join(item.get("reeval_triggers") or [])
            print(
                f"perf_dashboard: stale-needs-reeval {item.get('id')} "
                f"(verdict {item.get('verdict')}; triggers: {triggers}; "
                f"last_eval_commit {item.get('last_eval_commit')})"
            )
        print(
            f"perf_dashboard: --check-stale-ab: {len(stale)} stale A/B "
            f"entr{'y' if len(stale) == 1 else 'ies'}"
        )

    if args.ingest_baseline_md is not None:
        if args.id is None:
            print("perf_dashboard: --ingest-baseline-md requires --id", file=sys.stderr)
            return 2
        parsed = parse_baseline_md(args.ingest_baseline_md)
        snapshot = make_snapshot(
            snapshot_id=args.id,
            timestamp=args.timestamp or PRE_WAVE1_TIMESTAMP,
            commit=args.commit or PRE_WAVE1_COMMIT,
            label=args.label or PRE_WAVE1_LABEL,
            warm=parsed["warm"],
            cold=parsed["cold"],
            method={"source": str(args.ingest_baseline_md)},
        )
        upsert_snapshot(history, snapshot)
        did_ingest = True

    if args.ingest_bench_json:
        if args.id is None:
            print("perf_dashboard: --ingest-bench-json requires --id", file=sys.stderr)
            return 2
        existing = next(
            (s for s in history.get("snapshots", []) if s.get("id") == args.id), None
        )
        if existing is not None:
            warm, cold = _snapshot_warm_cold(existing)
        else:
            warm, cold = {}, {}
        if existing is not None:
            graal_warm, graal_cold = _snapshot_backend_warm_cold(
                existing, "graalvm")
        else:
            graal_warm, graal_cold = {}, {}
        graal_failed_all: dict[str, set[str]] = {"warm": set(), "cold": set()}
        sources = []
        bench_env: dict = {}
        bench_noisy = False
        # All raw campaign rows across --ingest-bench-json files, for the
        # longitudinal unpaired-cell fail-closed gate below (union
        # semantics, so a cell repaired by a later file does not trip it).
        bench_all_cells: list[dict] = []
        # Compiler self-performance accumulates like runtime cells: each
        # file clears its failed compiles before applying accepted ones,
        # and an existing snapshot's recorded compiles carry forward when
        # the new files carry none (see Note [Tier-4 Compile vs
        # Cold-E2E Split]).
        compile_cells: dict[str, dict[str, object]] = {}
        if existing is not None:
            _existing_compile = existing.get("compile_summary") or {}
            _existing_compile_cells = _existing_compile.get("cells")
            if isinstance(_existing_compile_cells, dict):
                for _ckey, _cval in _existing_compile_cells.items():
                    if isinstance(_ckey, str) and isinstance(_cval, dict):
                        compile_cells[_ckey] = dict(_cval)
        for bench_path in args.ingest_bench_json:
            # Single read/parse per file (see load_bench_cells_and_raw).
            cells, bench_raw = load_bench_cells_and_raw(bench_path)
            bench_all_cells.extend(cells)
            sources.append(str(bench_path))
            if (
                isinstance(bench_raw, dict)
                and bench_raw.get("tier") is not None
                and str(bench_raw.get("tier")).strip().lower() != "all"
                and not args.allow_partial_tier
            ):
                print(
                    "perf_dashboard: refusing longitudinal "
                    f"--ingest-bench-json with partial "
                    f"tier={bench_raw.get('tier')!r} (expected --tier all "
                    "so Tier-4 cells like json-parse-render stay paired; "
                    "pass --allow-partial-tier to override)",
                    file=sys.stderr,
                )
                return 2
            _reuse_ok, _reuse_reason = verify_reused_native_provenance(
                bench_raw)
            if not _reuse_ok:
                print(
                    f"perf_dashboard: {_reuse_reason} ({bench_path})",
                    file=sys.stderr,
                )
                return 2
            bench_noisy = (
                _merge_bench_env(bench_env, summary_host_env(bench_raw))
                or bench_noisy
            )
            # Sequential invalidation: each file in order clears its
            # failed/unresolved cells before applying its accepted cells,
            # so batched ingests match sequential single-file runs.
            failed = bench_failed_cell_ids(cells)
            for cell_id in failed["warm"]:
                warm.pop(cell_id, None)
            for cell_id in failed["cold"]:
                cold.pop(cell_id, None)
            for bad_compile_key in compile_failed_cell_ids(cells):
                compile_cells.pop(bad_compile_key, None)
            compile_cells.update(compile_cells_to_map(cells))
            file_warm, file_cold = _split_bench_map(bench_cells_to_map(cells))
            warm.update(file_warm)
            cold.update(file_cold)
            # GraalVM cells ride along in the same campaign JSON
            # (runtime "graalvm"); they merge into per-cell graal keys so
            # the head-to-head table can compare Temurin vs GraalVM over
            # the exact intersection. Temurin-only files leave them alone.
            graal_failed = backend_failed_cell_ids(cells, "graalvm")
            for cell_id in graal_failed["warm"]:
                graal_warm.pop(cell_id, None)
                graal_failed_all["warm"].add(cell_id)
            for cell_id in graal_failed["cold"]:
                graal_cold.pop(cell_id, None)
                graal_failed_all["cold"].add(cell_id)
            graal_file_warm, graal_file_cold = _split_backend_map(
                backend_cells_to_map(cells, "graalvm"))
            graal_warm.update(graal_file_warm)
            graal_cold.update(graal_file_cold)
        # Fail closed on unpaired/failed Temurin runtime cells in
        # longitudinal wave ingests. A job-0707-shaped payload (codegen or
        # execution failure surfacing as jvm_ms None / ratio None, fewer
        # than 2 Temurin blocks, or output-parity / classification
        # mismatch) would otherwise silently shrink the paired set: failed
        # rows are cleared above while the surviving fast cells keep the
        # snapshot looking healthy, manufacturing a fake geomean
        # improvement (survivor bias; INV-TEST-002, INV-TEST-003). Union
        # semantics apply, so a cell repaired by a later file in the same
        # batch does not trip the gate, and valid partial-tier merges
        # (e.g. T1-2 + T3-4 under --allow-partial-tier) only contain
        # attempted-and-paired rows per file, so they pass untouched.
        # Benign sub-tick native-timer degeneracy (every JVM block clean,
        # ratio None on native noise alone) is excluded exactly as the
        # A/B path treats it. Non-wave scratch ids keep the historical
        # silent-clear semantics pinned by FailedReingestTests. Explicit
        # overrides: name every failed cell via --allow-cell-regression,
        # or record an explicitly non-moving staging snapshot via
        # --allow-plumbing-stage.
        if _is_longitudinal_wave_id(args.id) and not args.allow_plumbing_stage:
            _failed_union = bench_failed_cell_ids(bench_all_cells)
            _benign: dict[str, set[str]] = {"warm": set(), "cold": set()}
            for _entry in bench_all_cells:
                if not isinstance(_entry, dict):
                    continue
                if _entry.get("runtime") != "temurin":
                    continue
                _parts = _bench_cell_parts(_entry)
                if _parts is None:
                    continue
                if _is_subtick_native_timer_degeneracy(_entry):
                    _benign[_parts[1]].add(_parts[0])
            _allowed_exact, _allowed_bare = _normalize_allowed_cells(
                args.allow_cell_regression)
            _uncovered: dict[str, list[str]] = {"warm": [], "cold": []}
            for _kind in ("warm", "cold"):
                for _cid in sorted(_failed_union.get(_kind, set())):
                    if _cid in _benign.get(_kind, set()):
                        continue
                    if _cell_is_allowed(
                            _cid, _allowed_exact, _allowed_bare):
                        continue
                    _uncovered[_kind].append(_cid)
            _uncovered_total = (
                len(_uncovered["warm"]) + len(_uncovered["cold"]))
            if _uncovered_total:
                _uncovered_desc = "; ".join(
                    f"{_kind}: {', '.join(_uncovered[_kind][:5])}"
                    f"{' (+more)' if len(_uncovered[_kind]) > 5 else ''}"
                    for _kind in ("warm", "cold")
                    if _uncovered[_kind]
                )
                print(
                    "perf_dashboard: refusing longitudinal "
                    f"--ingest-bench-json for {args.id!r} with "
                    f"{_uncovered_total} unpaired/failed temurin cell(s) "
                    f"(UNPAIRED_TEMURIN_CELL_LOSS {_uncovered_desc}); "
                    "failed cells were cleared from the paired set instead "
                    "of entering it (fix the cells, or drop the failed "
                    "rows from the payload) or pass --allow-cell-regression "
                    "CELL per failed cell, or --allow-plumbing-stage to "
                    "record an explicitly non-moving staging snapshot",
                    file=sys.stderr,
                )
                return 2
        if existing is not None:
            for env_key in ("host", "ncpu", "max_loadavg_1m"):
                if env_key not in bench_env and existing.get(env_key) is not None:
                    bench_env[env_key] = existing[env_key]
            if existing.get("noisy_host") is True:
                bench_noisy = True
        if _is_longitudinal_wave_id(args.id) and not args.allow_cross_host:
            expected_host = (existing or {}).get("host") or _canonical_wave_host(
                history, exclude_id=args.id
            )
            bench_host = bench_env.get("host")
            if expected_host and bench_host and bench_host != expected_host:
                print(
                    "perf_dashboard: refusing cross-host longitudinal wave "
                    f"ingest: bench host {bench_host!r} != expected wave "
                    f"host {expected_host!r} (pass --allow-cross-host or "
                    "use --ingest-ab)",
                    file=sys.stderr,
                )
                return 2
        snapshot = make_snapshot(
            snapshot_id=args.id,
            timestamp=args.timestamp or utc_now_iso(),
            commit=args.commit or _current_commit_short(),
            label=args.label or args.id,
            warm=warm,
            cold=cold,
            method={"sources": sources},
            host=bench_env.get("host"),
            ncpu=bench_env.get("ncpu"),
            max_loadavg_1m=bench_env.get("max_loadavg_1m"),
            noisy_host=bench_noisy if bench_env else None,
            compile_cells=compile_cells,
        )
        # GraalVM per-cell keys + summaries ride on the rebuilt snapshot
        # (only when GraalVM data is present, so Temurin-only histories
        # stay byte-identical). All other backend keys/summaries carry
        # over untouched from the existing snapshot.
        if graal_warm or graal_cold:
            _apply_backend_cells(
                snapshot["cells"], "graalvm", graal_warm, graal_cold,
                {"warm": set(), "cold": set()},
            )
            _store_backend_summaries(
                snapshot, "graalvm", graal_warm, graal_cold)
        if existing is not None:
            for _bkey in (
                    "clr_net10_warm", "clr_net10_cold", "clr_r2r_cold",
                    "clr_nativeaot_warm", "clr_nativeaot_cold",
                    "llvm_phaseb_warm", "llvm_phaseb_cold",
                    "wasmgc_wasmtime47_warm", "wasmgc_wasmtime47_cold",
                    "clr_nofib_summary", "llvm_phaseb_nofib_summary",
                    "wasmgc_nofib_summary"):
                if _bkey in existing and _bkey not in snapshot:
                    snapshot[_bkey] = existing[_bkey]
            if "graalvm_warm" in existing and not (graal_warm or graal_cold):
                snapshot["graalvm_warm"] = existing["graalvm_warm"]
            if "graalvm_cold" in existing and not (graal_warm or graal_cold):
                snapshot["graalvm_cold"] = existing["graalvm_cold"]
            # Backend per-cell keys survive the Temurin rebuild: the fresh
            # cells only carry Temurin keys, so copy every backend slot
            # from the existing snapshot (re-applied GraalVM maps win).
            for _cell_id, _existing_entry in (existing.get("cells") or {}).items():
                if not isinstance(_existing_entry, dict):
                    continue
                _entry = snapshot["cells"].get(_cell_id)
                if not isinstance(_entry, dict):
                    continue
                for _backend in ("graalvm", "clr_net10", "clr_r2r",
                                "clr_nativeaot", "llvm_phaseb",
                                "wasmgc_wasmtime47"):
                    _keys = _backend_cell_keys(_backend)
                    for _slot in _keys.values():
                        if (_slot in _existing_entry
                                and _entry.get(_slot) is None):
                            _entry[_slot] = _existing_entry[_slot]
                # Why-not records survive the Temurin rebuild alongside the
                # backend keys so Section 2 keeps explaining failed cells.
                _existing_failures = _existing_entry.get("backend_failures")
                if (isinstance(_existing_failures, dict)
                        and _existing_failures
                        and not isinstance(
                            _entry.get("backend_failures"), dict)):
                    _entry["backend_failures"] = {
                        key: dict(value)
                        for key, value in _existing_failures.items()
                        if isinstance(value, dict)
                    }
            # Failed GraalVM re-ingests clear stale per-cell keys that the
            # carry-over above just restored.
            _graal_keys = _backend_cell_keys("graalvm")
            for _cell_id in graal_failed_all["warm"]:
                _entry = snapshot["cells"].get(_cell_id)
                if isinstance(_entry, dict):
                    _entry[_graal_keys["warm_ratio"]] = None
                    _entry[_graal_keys["warm_ms"]] = None
                    _entry[_graal_keys["warm_native_ms"]] = None
            for _cell_id in graal_failed_all["cold"]:
                _entry = snapshot["cells"].get(_cell_id)
                if isinstance(_entry, dict):
                    _entry[_graal_keys["cold_ratio"]] = None
                    _entry[_graal_keys["cold_ms"]] = None
                    _entry[_graal_keys["cold_native_ms"]] = None
        if args.allow_plumbing_stage:
            method = snapshot.get("method")
            if not isinstance(method, dict):
                method = {}
                snapshot["method"] = method
            method["plumbing_stage"] = True
        if args.allow_cell_regression:
            method = snapshot.get("method")
            if not isinstance(method, dict):
                method = {}
                snapshot["method"] = method
            method["allowed_cell_regressions"] = list(
                args.allow_cell_regression)
        if existing is not None and "nofib_summary" in existing:
            snapshot["nofib_summary"] = existing["nofib_summary"]
        if existing is not None and "graal_nofib_summary" in existing:
            snapshot["graal_nofib_summary"] = existing["graal_nofib_summary"]
        # Stratified speed slots survive bench rebuilds untouched, exactly
        # like the canonical fast slots above.
        if existing is not None:
            for _speed_slot in (
                    "nofib_norm_summary", "nofib_slow_summary",
                    "graal_nofib_norm_summary",
                    "graal_nofib_slow_summary"):
                if _speed_slot in existing and _speed_slot not in snapshot:
                    snapshot[_speed_slot] = existing[_speed_slot]
        is_new_wave_snapshot = (
            existing is None
            and bool(history.get("snapshots"))
            and _is_longitudinal_wave_id(args.id)
        )
        explicit_collateral = (
            args.max_warm_geomean_regression_pct is not None
            or args.max_cold_geomean_regression_pct is not None
            or args.max_cell_regression_pct is not None
        )
        longitudinal_guarded = (
            _is_longitudinal_wave_id(args.id)
            and not args.allow_plumbing_stage
        )
        if longitudinal_guarded or explicit_collateral:
            warm_cap = (
                args.max_warm_geomean_regression_pct
                if args.max_warm_geomean_regression_pct is not None
                else (2.0 if longitudinal_guarded else None)
            )
            cold_cap = (
                args.max_cold_geomean_regression_pct
                if args.max_cold_geomean_regression_pct is not None
                else (5.0 if longitudinal_guarded else None)
            )
            cell_cap = (
                args.max_cell_regression_pct
                if args.max_cell_regression_pct is not None
                else (25.0 if longitudinal_guarded else None)
            )
        else:
            warm_cap = None
            cold_cap = None
            cell_cap = None
        if (
            is_new_wave_snapshot
            and not args.claim_target
            and args.min_geomean_drop_pct is None
            and not args.allow_plumbing_stage
            and not explicit_collateral
        ):
            print(
                "perf_dashboard: refusing longitudinal wave snapshot "
                f"{args.id!r} without --claim-target CELL[:MIN_DROP_PCT], "
                "--min-geomean-drop-pct PCT, or --allow-plumbing-stage "
                "(route non-moving experiments to --ingest-ab "
                "--ab-verdict opt-in|reject)",
                file=sys.stderr,
            )
            return 2
        if (
            args.claim_target
            or args.min_geomean_drop_pct is not None
            or warm_cap is not None
            or cold_cap is not None
            or cell_cap is not None
        ):
            if args.baseline_snapshot is not None:
                ref_snapshot = next(
                    (
                        s
                        for s in history.get("snapshots", [])
                        if s.get("id") == args.baseline_snapshot
                    ),
                    None,
                )
                if ref_snapshot is None:
                    print(
                        "perf_dashboard: --baseline-snapshot "
                        f"{args.baseline_snapshot!r} not found in history",
                        file=sys.stderr,
                    )
                    return 2
            else:
                prior = [
                    s
                    for s in history.get("snapshots", [])
                    if s.get("id") != args.id
                ]
                if not prior:
                    print(
                        "perf_dashboard: no prior snapshot in history to "
                        "evaluate --claim-target / --min-geomean-drop-pct "
                        "against (pass --baseline-snapshot)",
                        file=sys.stderr,
                    )
                    return 2
                snap_host = snapshot.get("host")
                if isinstance(snap_host, str) and snap_host:
                    same_host = [
                        s for s in prior if s.get("host") == snap_host
                    ]
                    ref_snapshot = same_host[-1] if same_host else prior[-1]
                else:
                    ref_snapshot = prior[-1]
            try:
                verify_wave_claims(
                    snapshot,
                    ref_snapshot,
                    claim_targets=args.claim_target,
                    min_geomean_drop_pct=args.min_geomean_drop_pct,
                    max_warm_geomean_regression_pct=warm_cap,
                    max_cold_geomean_regression_pct=cold_cap,
                    max_cell_regression_pct=cell_cap,
                    allowed_cell_regressions=args.allow_cell_regression,
                    allow_native_rebaseline=args.allow_native_rebaseline,
                )
            except ValueError as exc:
                print(f"{exc}", file=sys.stderr)
                return 2
            if args.allow_plumbing_stage:
                method = snapshot.get("method")
                if not isinstance(method, dict):
                    method = {}
                    snapshot["method"] = method
                method["plumbing_stage"] = True
        upsert_snapshot(history, snapshot)
        did_ingest = True

    backend_ingest_plan: list[tuple[str, list]] = [
        ("clr-bench", args.ingest_clr_bench_json, ["clr_net10", "clr_r2r"]),
        ("clr-aot", args.ingest_clr_aot_bench_json, ["clr_nativeaot",
                                                    "clr_r2r"]),
        ("llvm", args.ingest_llvm_bench_json, ["llvm_phaseb"]),
        ("wasm", args.ingest_wasm_bench_json, ["wasmgc_wasmtime47"]),
    ]
    if any(paths for _, paths, _ in backend_ingest_plan):
        if args.id is None:
            print(
                "perf_dashboard: --ingest-clr-bench-json / "
                "--ingest-clr-aot-bench-json / --ingest-llvm-bench-json "
                "require --id",
                file=sys.stderr,
            )
            return 2
        backend_existing = next(
            (s for s in history.get("snapshots", [])
             if s.get("id") == args.id),
            None,
        )
        if backend_existing is not None:
            backend_snapshot = backend_existing
        else:
            backend_snapshot = make_snapshot(
                snapshot_id=args.id,
                timestamp=args.timestamp or utc_now_iso(),
                commit=args.commit or _current_commit_short(),
                label=args.label or args.id,
                warm={},
                cold={},
            )
        if backend_snapshot.get("cells") is None:
            backend_snapshot["cells"] = {}
        # Per-backend accumulator maps, seeded from the existing snapshot
        # so partial re-ingests merge instead of dropping prior cells.
        backend_maps: dict[str, dict[str, dict]] = {}
        for _, _, _backends in backend_ingest_plan:
            for _backend in _backends:
                if _backend not in backend_maps:
                    _w, _c = _snapshot_backend_warm_cold(
                        backend_snapshot, _backend)
                    backend_maps[_backend] = {"warm": _w, "cold": _c}
        # INV-TEST-004 quarantine accumulators: synthetic-kernel payloads
        # merge here instead of into backend_maps, so they never reach
        # the head-to-head .hs-compiler table.
        quarantine_maps: dict[str, dict[str, dict]] = {}
        quarantine_reasons: dict[str, list[str]] = {}
        quarantine_sources: dict[str, list[str]] = {}
        backend_provenance: dict[str, list[dict]] = {}
        backend_failed_all: dict[str, dict[str, set[str]]] = {}
        backend_failure_details: dict[
            str, dict[str, dict[str, str]]] = {}
        backend_whynot: dict[str, dict[str, dict[str, str]]] = {}
        # Canonical manifest hashes are file-independent: resolve them at
        # most once per ingest instead of re-walking the suite manifest
        # and re-hashing ~39 committed .hs sources for every file.
        _canon_hashes: dict[str, str] | None = None
        for flag_name, flag_paths, flag_backends in backend_ingest_plan:
            for bench_path in flag_paths:
                # Single read/parse per file (see load_bench_cells_and_raw).
                bench_cells, bench_raw = load_bench_cells_and_raw(bench_path)
                # Canonical suite35 receipts ride the same flags: pair
                # proven cells into the maps, keep every other cell's
                # exact why-not status + note (never into geomeans).
                _receipt_cells = canonical_receipt_cells(bench_raw)
                if _receipt_cells and _canon_hashes is None:
                    _canon_hashes = canonical_source_hashes()
                # INV-TEST-004 gate: quarantine synthetic corpora, refuse
                # invalid provenance claims fail-closed, ingest verified
                # canonical payloads and legacy (claim-free) payloads.
                _gated_ids = sorted({
                    parts[0]
                    for entry in bench_cells
                    if isinstance(entry, dict)
                    for parts in [_bench_cell_parts(entry)]
                    if parts is not None
                })
                verdict, gate_reason = gate_nonjvm_bench_payload(
                    bench_raw, _gated_ids)
                if verdict == "refuse":
                    print(
                        f"perf_dashboard: {gate_reason} "
                        f"(file {bench_path})",
                        file=sys.stderr,
                    )
                    return 2
                for _backend in flag_backends:
                    record = {
                        "source": str(bench_path),
                        "verdict": verdict,
                        "reason": gate_reason,
                    }
                    backend_provenance.setdefault(
                        _backend, []).append(record)
                    if verdict == "quarantine":
                        _q = quarantine_maps.setdefault(
                            _backend, {"warm": {}, "cold": {}})
                        # Mirrors backend re-ingest invalidation: cells the
                        # corpus no longer resolves leave the archive.
                        _qfailed = backend_failed_cell_ids(
                            bench_cells, _backend)
                        for _cid in _qfailed["warm"]:
                            _q["warm"].pop(_cid, None)
                        for _cid in _qfailed["cold"]:
                            _q["cold"].pop(_cid, None)
                        _mapped = backend_cells_to_map(
                            bench_cells, _backend)
                        _qw, _qc = _split_backend_map(_mapped)
                        _q["warm"].update(_qw)
                        _q["cold"].update(_qc)
                        if gate_reason not in quarantine_reasons.setdefault(
                                _backend, []):
                            quarantine_reasons[_backend].append(gate_reason)
                        if str(bench_path) not in quarantine_sources.setdefault(
                                _backend, []):
                            quarantine_sources[_backend].append(
                                str(bench_path))
                        continue
                    _failed = backend_failed_cell_ids(bench_cells, _backend)
                    _details = backend_failure_records(bench_cells, _backend)
                    _acc = backend_failed_all.setdefault(
                        _backend, {"warm": set(), "cold": set()})
                    _det = backend_failure_details.setdefault(
                        _backend, {"warm": {}, "cold": {}})
                    for _cell_id in _failed["warm"]:
                        backend_maps[_backend]["warm"].pop(_cell_id, None)
                        _acc["warm"].add(_cell_id)
                    for _cell_id in _failed["cold"]:
                        backend_maps[_backend]["cold"].pop(_cell_id, None)
                        _acc["cold"].add(_cell_id)
                    _det["warm"].update(_details["warm"])
                    _det["cold"].update(_details["cold"])
                    _mapped = backend_cells_to_map(bench_cells, _backend)
                    _w, _c = _split_backend_map(_mapped)
                    backend_maps[_backend]["warm"].update(_w)
                    backend_maps[_backend]["cold"].update(_c)
                    # A later file in the same batch can repair an earlier
                    # failure: successfully (re-)ingested cells leave the
                    # failed set (and drop their why-not record) so
                    # sequential single-file runs match.
                    for _cell_id in _w:
                        _acc["warm"].discard(_cell_id)
                        _det["warm"].pop(_cell_id, None)
                    for _cell_id in _c:
                        _acc["cold"].discard(_cell_id)
                        _det["cold"].pop(_cell_id, None)
                    if _receipt_cells:
                        _cw, _cc, _cf, _cwhy = canonical_backend_cell_maps(
                            _receipt_cells, _backend,
                            provenance_accepted=(verdict == "accept"),
                            expected_hashes=_canon_hashes or {},
                        )
                        backend_maps[_backend]["warm"].update(_cw)
                        backend_maps[_backend]["cold"].update(_cc)
                        for _cell_id in _cf["warm"]:
                            backend_maps[_backend]["warm"].pop(
                                _cell_id, None)
                            _acc["warm"].add(_cell_id)
                        for _cell_id in _cf["cold"]:
                            backend_maps[_backend]["cold"].pop(
                                _cell_id, None)
                            _acc["cold"].add(_cell_id)
                        _cwhynot = backend_whynot.setdefault(_backend, {})
                        _cwhynot.update(_cwhy)
                        _det["warm"].update(_cwhy)
                        for _cell_id in _cw:
                            _acc["warm"].discard(_cell_id)
                            _cwhynot.pop(_cell_id, None)
                            _det["warm"].pop(_cell_id, None)
                        for _cell_id in _cc:
                            _acc["cold"].discard(_cell_id)
                            _cwhynot.pop(_cell_id, None)
                            _det["cold"].pop(_cell_id, None)
                method = backend_snapshot.get("method")
                if not isinstance(method, dict):
                    method = {}
                    backend_snapshot["method"] = method
                sources = method.get("backend_sources")
                if not isinstance(sources, dict):
                    sources = {}
                    method["backend_sources"] = sources
                seen = sources.get(flag_name)
                if not isinstance(seen, list):
                    seen = []
                    sources[flag_name] = seen
                seen.append(str(bench_path))
        # Partial-subset guardrail: non-JVM backends must either resolve
        # all 39 cells or pass --allow-partial-backend-cells. The JVM
        # --tier all guardrail above is untouched.
        for _, _, _backends in backend_ingest_plan:
            for _backend in _backends:
                _resolved = (len(set(backend_maps[_backend]["warm"])
                                 | set(backend_maps[_backend]["cold"])))
                if 0 < _resolved < EXPECTED_BACKEND_CELLS \
                        and not args.allow_partial_backend_cells:
                    print(
                        "perf_dashboard: refusing partial backend ingest "
                        f"for {_backend} with {_resolved}/"
                        f"{EXPECTED_BACKEND_CELLS} resolved cells "
                        "(pass --allow-partial-backend-cells to ingest "
                        "a partial non-JVM subset)",
                        file=sys.stderr,
                    )
                    return 2
        for _, _, _backends in backend_ingest_plan:
            for _backend in _backends:
                _w = backend_maps[_backend]["warm"]
                _c = backend_maps[_backend]["cold"]
                _failed = backend_failed_all.get(_backend, {"warm": set(),
                                                            "cold": set()})
                _det = backend_failure_details.get(_backend, {"warm": {},
                                                              "cold": {}})
                if _w or _c or _failed["warm"] or _failed["cold"]:
                    _apply_backend_cells(
                        backend_snapshot["cells"], _backend, _w, _c,
                        _failed, _det, backend_whynot.get(_backend),
                    )
                    _store_backend_summaries(
                        backend_snapshot, _backend, _w, _c)
        # INV-TEST-004: quarantined synthetic kernels land in the archive
        # (never in per-cell head-to-head keys); per-backend ingest
        # provenance rides on the snapshot for auditability.
        if quarantine_maps:
            archive = backend_snapshot.get("synthetic_kernel_archive")
            if not isinstance(archive, dict):
                archive = {}
                backend_snapshot["synthetic_kernel_archive"] = archive
            for _backend, _qm in quarantine_maps.items():
                _existing_slot = archive.get(_backend)
                _has_old = (
                    isinstance(_existing_slot, dict)
                    and bool(_existing_slot.get("warm_cells")
                             or _existing_slot.get("cold_cells"))
                )
                if not _qm["warm"] and not _qm["cold"] and not _has_old:
                    continue
                _quarantine_backend_cells(
                    archive, _backend, _qm["warm"], _qm["cold"],
                    "; ".join(quarantine_reasons.get(_backend, ["synthetic"])),
                    ", ".join(quarantine_sources.get(_backend, [])),
                )
        if backend_provenance:
            prov = backend_snapshot.setdefault("backend_provenance", {})
            if not isinstance(prov, dict):
                prov = {}
                backend_snapshot["backend_provenance"] = prov
            for _backend, _records in backend_provenance.items():
                existing = prov.get(_backend)
                if not isinstance(existing, list):
                    existing = []
                    prov[_backend] = existing
                seen = {r.get("source") for r in existing}
                for _record in _records:
                    if _record.get("source") not in seen:
                        existing.append(_record)
                        seen.add(_record.get("source"))
        # Re-ingest invalidation for backend cells: entries whose backend
        # keys all cleared back to None stay as explicit null slots (so
        # SVG polylines skip them) without touching Temurin keys.
        upsert_snapshot(history, backend_snapshot)
        did_ingest = True

    if args.ingest_nofib_json is not None:
        target_id = args.nofib_into or args.id
        if target_id is None:
            if not history.get("snapshots"):
                print(
                    "perf_dashboard: --ingest-nofib-json requires --id, "
                    "--nofib-into, or a non-empty history",
                    file=sys.stderr,
                )
                return 2
            target_id = history["snapshots"][-1]["id"]
        snapshot = next(
            (s for s in history.get("snapshots", []) if s.get("id") == target_id), None
        )
        if snapshot is None:
            print(
                f"perf_dashboard: no snapshot {target_id!r} for nofib ingest",
                file=sys.stderr,
            )
            return 2
        try:
            nofib_data = load_nofib_json(args.ingest_nofib_json)
        except ValueError as exc:
            print(f"{exc}", file=sys.stderr)
            return 2
        if (
            _is_longitudinal_wave_id(target_id)
            and not args.allow_cross_host
            and not snapshot.get("host")
        ):
            nofib_host = _extract_nofib_host(nofib_data)
            expected_host = _canonical_wave_host(history, exclude_id=target_id)
            if expected_host and nofib_host and nofib_host != expected_host:
                print(
                    "perf_dashboard: refusing cross-host longitudinal NoFib "
                    f"ingest: nofib host {nofib_host!r} != expected wave "
                    f"host {expected_host!r} (pass --allow-cross-host to "
                    "override)",
                    file=sys.stderr,
                )
                return 2
        try:
            attach_nofib(
                snapshot, nofib_data,
                allow_cross_host=args.allow_cross_host,
            )
        except ValueError as exc:
            print(f"{exc}", file=sys.stderr)
            return 2
        history["snapshots"] = sorted(
            history["snapshots"],
            key=lambda s: (s.get("timestamp", ""), s.get("id", "")),
        )
        did_ingest = True

    if args.ingest_graal_nofib_json is not None:
        target_id = args.nofib_into or args.id
        if target_id is None:
            if not history.get("snapshots"):
                print(
                    "perf_dashboard: --ingest-graal-nofib-json requires "
                    "--id, --nofib-into, or a non-empty history",
                    file=sys.stderr,
                )
                return 2
            target_id = history["snapshots"][-1]["id"]
        snapshot = next(
            (s for s in history.get("snapshots", []) if s.get("id") == target_id), None
        )
        if snapshot is None:
            print(
                f"perf_dashboard: no snapshot {target_id!r} for graal nofib ingest",
                file=sys.stderr,
            )
            return 2
        try:
            graal_nofib_data = load_nofib_json(args.ingest_graal_nofib_json)
        except ValueError as exc:
            print(f"{exc}", file=sys.stderr)
            return 2
        if (
            _is_longitudinal_wave_id(target_id)
            and not args.allow_cross_host
            and not snapshot.get("host")
        ):
            nofib_host = _extract_nofib_host(graal_nofib_data)
            expected_host = _canonical_wave_host(history, exclude_id=target_id)
            if expected_host and nofib_host and nofib_host != expected_host:
                print(
                    "perf_dashboard: refusing cross-host longitudinal NoFib "
                    f"ingest: nofib host {nofib_host!r} != expected wave "
                    f"host {expected_host!r} (pass --allow-cross-host to "
                    "override)",
                    file=sys.stderr,
                )
                return 2
        try:
            attach_graal_nofib(
                snapshot, graal_nofib_data,
                allow_cross_host=args.allow_cross_host)
        except ValueError as exc:
            print(f"{exc}", file=sys.stderr)
            return 2
        history["snapshots"] = sorted(
            history["snapshots"],
            key=lambda s: (s.get("timestamp", ""), s.get("id", "")),
        )
        did_ingest = True

    for _strat_flag, _strat_path, _strat_speed, _strat_variant in (
        ("--ingest-nofib-norm-json", args.ingest_nofib_norm_json,
         "norm", "temurin"),
        ("--ingest-nofib-slow-json", args.ingest_nofib_slow_json,
         "slow", "temurin"),
        ("--ingest-graal-nofib-norm-json",
         args.ingest_graal_nofib_norm_json, "norm", "graal"),
        ("--ingest-graal-nofib-slow-json",
         args.ingest_graal_nofib_slow_json, "slow", "graal"),
    ):
        if _strat_path is None:
            continue
        target_id = args.nofib_into or args.id
        if target_id is None:
            if not history.get("snapshots"):
                print(
                    f"perf_dashboard: {_strat_flag} requires --id, "
                    "--nofib-into, or a non-empty history",
                    file=sys.stderr,
                )
                return 2
            target_id = history["snapshots"][-1]["id"]
        snapshot = next(
            (s for s in history.get("snapshots", []) if s.get("id") == target_id),
            None,
        )
        if snapshot is None:
            print(
                f"perf_dashboard: no snapshot {target_id!r} for "
                f"{_strat_flag[2:]} ingest",
                file=sys.stderr,
            )
            return 2
        try:
            _strat_data = load_nofib_json(_strat_path)
        except ValueError as exc:
            print(f"{exc}", file=sys.stderr)
            return 2
        if (
            _is_longitudinal_wave_id(target_id)
            and not args.allow_cross_host
            and not snapshot.get("host")
        ):
            nofib_host = _extract_nofib_host(_strat_data)
            expected_host = _canonical_wave_host(history, exclude_id=target_id)
            if expected_host and nofib_host and nofib_host != expected_host:
                print(
                    "perf_dashboard: refusing cross-host longitudinal NoFib "
                    f"ingest: nofib host {nofib_host!r} != expected wave "
                    f"host {expected_host!r} (pass --allow-cross-host to "
                    "override)",
                    file=sys.stderr,
                )
                return 2
        try:
            attach_nofib_speed(
                snapshot, _strat_data, speed=_strat_speed,
                variant=_strat_variant,
                allow_cross_host=args.allow_cross_host)
        except ValueError as exc:
            print(f"{exc}", file=sys.stderr)
            return 2
        history["snapshots"] = sorted(
            history["snapshots"],
            key=lambda s: (s.get("timestamp", ""), s.get("id", "")),
        )
        did_ingest = True

    for _nofib_flag, _nofib_path, _nofib_attach, _nofib_name in (
        ("--ingest-clr-nofib-json", args.ingest_clr_nofib_json,
         attach_clr_nofib, "clr"),
        ("--ingest-llvm-nofib-json", args.ingest_llvm_nofib_json,
         attach_llvm_nofib, "llvm"),
        ("--ingest-wasm-nofib-json", args.ingest_wasm_nofib_json,
         attach_wasmgc_nofib, "wasm"),
    ):
        if _nofib_path is None:
            continue
        target_id = args.nofib_into or args.id
        if target_id is None:
            if not history.get("snapshots"):
                print(
                    f"perf_dashboard: {_nofib_flag} requires --id, "
                    "--nofib-into, or a non-empty history",
                    file=sys.stderr,
                )
                return 2
            target_id = history["snapshots"][-1]["id"]
        snapshot = next(
            (s for s in history.get("snapshots", []) if s.get("id") == target_id),
            None,
        )
        if snapshot is None:
            print(
                f"perf_dashboard: no snapshot {target_id!r} for "
                f"{_nofib_name} nofib ingest",
                file=sys.stderr,
            )
            return 2
        try:
            _nofib_data = load_nofib_json(_nofib_path)
        except ValueError as exc:
            print(f"{exc}", file=sys.stderr)
            return 2
        # INV-TEST-004 gate for non-JVM NoFib summaries: quarantine
        # synthetic corpora, refuse invalid provenance claims fail-closed.
        try:
            _nofib_raw = json.loads(Path(_nofib_path).read_text(
                encoding="utf-8"))
        except (OSError, ValueError):
            _nofib_raw = _nofib_data
        _nofib_verdict, _nofib_reason = gate_nonjvm_nofib_payload(_nofib_raw)
        if _nofib_verdict == "refuse":
            print(
                f"perf_dashboard: {_nofib_reason} "
                f"(file {_nofib_path})",
                file=sys.stderr,
            )
            return 2
        if _nofib_verdict == "quarantine":
            _slot = quarantine_slot_for_nofib(_nofib_flag)
            try:
                _arch_summary = _build_nofib_summary(_nofib_data)
            except ValueError as exc:
                print(f"{exc}", file=sys.stderr)
                return 2
            archive = snapshot.get("synthetic_kernel_archive")
            if not isinstance(archive, dict):
                archive = {}
                snapshot["synthetic_kernel_archive"] = archive
            entry = archive.setdefault(_slot, {
                "sources": [], "reasons": [],
            })
            if not isinstance(entry, dict):
                entry = {"sources": [], "reasons": []}
                archive[_slot] = entry
            entry["nofib_summary"] = _arch_summary
            entry["resolved_cells"] = _arch_summary.get("passed")
            entry["total_cells"] = _arch_summary.get("total")
            if str(_nofib_path) not in entry.setdefault("sources", []):
                entry["sources"].append(str(_nofib_path))
            if _nofib_reason not in entry.setdefault("reasons", []):
                entry["reasons"].append(_nofib_reason)
            history["snapshots"] = sorted(
                history["snapshots"],
                key=lambda s: (s.get("timestamp", ""), s.get("id", "")),
            )
            did_ingest = True
            continue
        if (
            _is_longitudinal_wave_id(target_id)
            and not args.allow_cross_host
            and not snapshot.get("host")
        ):
            nofib_host = _extract_nofib_host(_nofib_data)
            expected_host = _canonical_wave_host(history, exclude_id=target_id)
            if expected_host and nofib_host and nofib_host != expected_host:
                print(
                    "perf_dashboard: refusing cross-host longitudinal NoFib "
                    f"ingest: nofib host {nofib_host!r} != expected wave "
                    f"host {expected_host!r} (pass --allow-cross-host to "
                    "override)",
                    file=sys.stderr,
                )
                return 2
        try:
            _nofib_attach(
                snapshot, _nofib_data,
                allow_cross_host=args.allow_cross_host)
        except ValueError as exc:
            print(f"{exc}", file=sys.stderr)
            return 2
        if _nofib_verdict == "accept":
            prov = snapshot.setdefault("backend_provenance", {})
            if not isinstance(prov, dict):
                prov = {}
                snapshot["backend_provenance"] = prov
            slot_key = quarantine_slot_for_nofib(_nofib_flag)
            records = prov.setdefault(slot_key, [])
            if not isinstance(records, list):
                records = []
                prov[slot_key] = records
            if str(_nofib_path) not in {
                    r.get("source") for r in records
                    if isinstance(r, dict)}:
                records.append({
                    "source": str(_nofib_path),
                    "verdict": _nofib_verdict,
                    "reason": _nofib_reason,
                })
        history["snapshots"] = sorted(
            history["snapshots"],
            key=lambda s: (s.get("timestamp", ""), s.get("id", "")),
        )
        did_ingest = True

    if args.ingest_ab:
        ab_pairs = [
            ("temurin_warm", args.ab_base_temurin_warm,
             args.ab_exp_temurin_warm, "temurin"),
            ("graal_warm", args.ab_base_graal_warm,
             args.ab_exp_graal_warm, "graalvm"),
            ("temurin_nofib", args.ab_base_temurin_nofib,
             args.ab_exp_temurin_nofib, None),
            ("graal_nofib", args.ab_base_graal_nofib,
             args.ab_exp_graal_nofib, None),
        ]
        for _key, base_path, exp_path, _runtime in ab_pairs:
            if (base_path is None) != (exp_path is None):
                print(
                    "perf_dashboard: --ingest-ab requires both base and "
                    "experiment paths for each provided metric pair",
                    file=sys.stderr,
                )
                return 2
        for ab_id in args.ingest_ab:
            existing_ab = next(
                (
                    e for e in history.get("ab_experiments", [])
                    if e.get("id") == ab_id
                ),
                None,
            )
            entry: dict = {
                "id": ab_id,
                "label": args.ab_label or ab_id,
                "commit": args.ab_commit or _current_commit_short(),
                "timestamp": args.ab_timestamp or utc_now_iso(),
                "verdict": args.ab_verdict or "opt-in",
                "notes": args.ab_notes or "",
            }
            if isinstance(existing_ab, dict):
                # Additive Wave 41 epoch metadata survives re-ingest: a new
                # measurement refreshes payload deltas, never drops the
                # staleness bookkeeping (run_ab_reeval.py owns updates).
                for _additive in (
                    "flag",
                    "compiler_epoch",
                    "last_eval_commit",
                    "staleness_state",
                    "reeval_triggers",
                    "suite_manifest_sha256",
                    "eval_history",
                    "interaction_group",
                ):
                    if _additive in existing_ab:
                        entry[_additive] = existing_ab[_additive]
            if args.ab_reconsider_when is not None:
                entry["reconsider_when"] = args.ab_reconsider_when
            elif (
                isinstance(existing_ab, dict)
                and isinstance(existing_ab.get("reconsider_when"), str)
                and existing_ab["reconsider_when"].strip()
            ):
                entry["reconsider_when"] = existing_ab["reconsider_when"]
            elif ab_id in AB_RECONSIDER_TRIGGERS:
                entry["reconsider_when"] = AB_RECONSIDER_TRIGGERS[ab_id]
            if entry["verdict"] not in AB_VERDICTS:
                print(
                    f"perf_dashboard: unsupported --ab-verdict "
                    f"{entry['verdict']!r} "
                    f"(expected one of {', '.join(AB_VERDICTS)})",
                    file=sys.stderr,
                )
                return 2
            shared_override: bool | None = (
                True if args.ab_shared_native else None
            )
            for key, base_path, exp_path, runtime in ab_pairs:
                if base_path is None or exp_path is None:
                    continue
                if runtime is not None:
                    entry[key] = ab_compute_warm_metric(
                        base_path, exp_path, runtime,
                        shared_native=shared_override)
                else:
                    entry[key] = ab_compute_nofib_metric(
                        base_path, exp_path, shared_native=shared_override)
            if args.ab_shared_native:
                entry["ab_shared_native"] = True
            crashed = _ab_entry_crashed_cells(entry)
            entry["crashed_or_dropped_cells"] = crashed
            entry["has_crashes"] = bool(crashed)
            if entry["verdict"] == "promote" and crashed:
                names = ", ".join(crashed)
                print(
                    f"perf_dashboard: refusing --ab-verdict promote for "
                    f"{ab_id!r}: {len(crashed)} crashed/dropped cell(s) "
                    f"CRASHED / INVALID ({names}); re-ingest with "
                    f"--ab-verdict reject (or opt-in) to record the "
                    f"failure with its crash badge visible",
                    file=sys.stderr,
                )
                return 2
            upsert_ab_experiment(history, entry)
            did_ingest = True

    if did_ingest:
        save_history(args.history, history)

    if args.render:
        history = load_history(args.history)
        args.md_out.parent.mkdir(parents=True, exist_ok=True)
        args.md_out.write_text(render_markdown(history), encoding="utf-8")
        args.html_out.parent.mkdir(parents=True, exist_ok=True)
        args.html_out.write_text(render_html(history), encoding="utf-8")
        print(f"wrote {args.md_out} and {args.html_out}")

    if not did_ingest and not args.render and not args.check_stale_ab:
        build_parser().print_help()
        return 2
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
