#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0017 machine-generated support & known-limit claim matrix.

Computes ``docs/reports/support-matrix.json`` and
``docs/reports/SUPPORT-MATRIX.md`` deterministically from live repository
machine data. No volatile wall-clock timestamps appear anywhere in the
output: every number is recomputed from the tree on each run.

Sources (all live, all verified by ``--check``):
  - ``sources/manifest.json``: pinned GHC / JDK / profile provenance.
  - ``state/ghc-testsuite/ledger.json`` via
    ``scripts/ghc_testsuite_ledger.py`` :func:`read` and :func:`report`:
    upstream GHC testsuite conformance (ghc_source_rev, retained/active
    record counts, normal-way PASS table, g1 SKIPPED counts).
  - ``primops/PIN.json``, ``primops/implemented-names.txt``,
    ``primops/target_defined.json``: implemented primop counts and the
    target-defined edge entries (D-032, D-035 defects live in DEFECTS.md).
  - ``packages/status.json``: the 60-package overlay by category,
    classification, and verification status.
  - ``DEFECTS.md``: the D-001..D-048 closure checklist.
  - ``Makefile``: every ``evidence_targets`` entry must name a real target.
  - Every ``evidence_files`` entry must exist; its SHA-256 is recorded.

Usage:
  python3 scripts/generate_support_matrix.py --write   # regenerate reports
  python3 scripts/generate_support_matrix.py --check   # verify byte-identical
"""
from __future__ import annotations

import argparse
import hashlib
import json
import re
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

import ghc_testsuite_ledger as ledger  # noqa: E402

JSON_PATH = ROOT / "docs" / "reports" / "support-matrix.json"
MD_PATH = ROOT / "docs" / "reports" / "SUPPORT-MATRIX.md"

SPEC_VERSION = "goal0017-v1"

# ---------------------------------------------------------------------------
# Evidence-backed feature claims. evidence_files are repo-relative paths that
# must exist (their SHA-256 is recorded); evidence_targets must be real
# Makefile targets. rationale is required for every non-specified claim and
# present for specified claims as the executable-evidence note.


def _specified_rationale(targets: list[str]) -> str:
    """INV-TEST-002 truthful rationale for a specified product claim.

    Names the executable gate targets and test/contract files that verify the
    surface; never claims this matrix's own ``--check`` executed them.
    """
    return (
        "Specified product surface: verified by executable gate target(s) "
        + ", ".join(targets)
        + " and test/contract file(s)."
    )


def _claims() -> list[dict]:
    specified = "specified"
    target_defined = "target-defined"
    impl_dep = "implementation-dependent"
    unsupported = "unsupported"
    return [
        {
            "id": "comp-jstg-adapter",
            "classification": specified,
            "title": "Post-unarise GHC 9.14 -> JSTG v2 deterministic adapter",
            "invariants": ["INV-COMP-001", "INV-COMP-002"],
            "goals": ["Goal 0002", "Goal 0003", "Goal 0022", "Goal 0028"],
            "rationale": _specified_rationale(["adapter-tests", "jstg2-tests"]),
            "evidence_files": [
                "patches/ghc/adapter/test_bundle.py",
                "patches/ghc/adapter/test_refuse.py",
                "patches/ghc/jstg/test_canonical.py",
                "patches/ghc/jstg/validate.py",
            ],
            "evidence_targets": ["adapter-tests", "jstg2-tests"],
        },
        {
            "id": "comp-jvm-backend",
            "classification": specified,
            "title": "Verifier-safe JVM bytecode kernel and pure-Haskell no-Python/no-JDK source-to-JAR compiler",
            "invariants": ["INV-COMP-001"],
            "goals": ["Goal 0004", "Goal 0029", "Goal 0030"],
            "rationale": _specified_rationale(["backend-tests", "compiler-test"]),
            "evidence_files": [
                "backend/tests/test_lower.py",
                "backend/tests/test_verify.py",
                "jvm/compiler/src/ghcjvm/compiler/Admission.java",
            ],
            "evidence_targets": ["backend-tests", "compiler-test"],
        },
        {
            "id": "rts-lazy-caf",
            "classification": specified,
            "title": "Lazy closures, Thunk indirection, PAP arity dispatch, blackholes, staged CafRegistry",
            "invariants": ["INV-RTS-003", "INV-RTS-004"],
            "goals": ["Goal 0005", "Goal 0006"],
            "rationale": _specified_rationale(["rts-iface-check", "r3-checks"]),
            "evidence_files": [
                "jvm/rts/src/ghcjvm/rts/Thunk.java",
                "jvm/rts/src/ghcjvm/rts/Pap.java",
                "jvm/rts/src/ghcjvm/rts/CafRegistry.java",
                "jvm/rts/test/ghcjvm/rts/BlackholeHelloCheck.java",
            ],
            "evidence_targets": ["rts-iface-check", "r3-checks"],
        },
        {
            "id": "rts-explicit-stack",
            "classification": specified,
            "title": "Explicit Fiber/Stack trampoline under the Abi.DEFAULT_FUEL quantum, synchronous/asynchronous exception unwinding",
            "invariants": [
                "INV-STACK-001",
                "INV-STACK-002",
                "INV-STACK-003",
                "INV-STACK-004",
                "INV-STACK-005",
            ],
            "goals": ["Goal 0007", "Goal 0008"],
            "rationale": _specified_rationale(
                ["rts-iface-check", "rts-catch-mask-restore-check", "rts-opt-gc-check"]
            ),
            "evidence_files": [
                "jvm/rts/src/ghcjvm/rts/Stack.java",
                "jvm/rts/src/ghcjvm/rts/Fiber.java",
                "jvm/rts/src/ghcjvm/rts/CatchFrame.java",
                "jvm/rts/src/ghcjvm/rts/UnderflowFrame.java",
                "jvm/rts/test/ghcjvm/rts/CatchMaskRestoreCheck.java",
            ],
            "evidence_targets": [
                "rts-iface-check",
                "rts-catch-mask-restore-check",
                "rts-opt-gc-check",
            ],
        },
        {
            "id": "rts-scheduler-mvar-stm",
            "classification": specified,
            "title": "Capabilities, fibers, unified wait/wake ownership, MVar, synchronous throwTo, TVar STM (atomically/retry/orElse), sparks, timers",
            "invariants": ["INV-RTS-001", "INV-RTS-002"],
            "goals": ["Goal 0009", "Goal 0010", "Goal 0023"],
            "rationale": _specified_rationale(
                ["rts-stm-multi-tvar-retry-check", "rts-wait-litmus"]
            ),
            "evidence_files": [
                "jvm/rts/src/ghcjvm/rts/Scheduler.java",
                "jvm/rts/src/ghcjvm/rts/MVar.java",
                "jvm/rts/src/ghcjvm/rts/Stm.java",
                "jvm/rts/src/ghcjvm/rts/TVar.java",
                "jvm/rts/test/ghcjvm/rts/MVarCheck.java",
                "jvm/rts/test/ghcjvm/rts/StmMultiTVarRetryCheck.java",
            ],
            "evidence_targets": ["rts-stm-multi-tvar-retry-check", "rts-wait-litmus"],
        },
        {
            "id": "rts-primitive-memory",
            "classification": specified,
            "title": "ByteArray# (heap and FFM pinned), SmallArray#, Addr# checked offsets, StablePtr#, StableName#",
            "invariants": ["INV-HEAP-001"],
            "goals": ["Goal 0011", "Goal 0024"],
            "rationale": _specified_rationale(
                ["rts-aligned-pinned-bytearray-check", "rts-iface-check"]
            ),
            "evidence_files": [
                "jvm/rts/src/ghcjvm/rts/ByteArray.java",
                "jvm/rts/test/ghcjvm/rts/AlignedPinnedByteArrayCheck.java",
            ],
            "evidence_targets": ["rts-aligned-pinned-bytearray-check", "rts-iface-check"],
        },
        {
            "id": "rts-hrp-weak-finalizers",
            "classification": specified,
            "title": "Haskell Reachability Pass (WeakTrace.runPass), Weak# firing, Haskell/C finalizer scheduling, performGC routing",
            "invariants": ["INV-HEAP-002", "INV-HEAP-003"],
            "goals": ["Goal 0012", "Goal 0027"],
            "rationale": _specified_rationale(["rts-weak-check", "rts-opt-gc-check"]),
            "evidence_files": [
                "jvm/rts/src/ghcjvm/rts/WeakTrace.java",
                "jvm/rts/src/ghcjvm/rts/Weak.java",
                "jvm/rts/src/ghcjvm/rts/RootSnapshot.java",
                "jvm/rts/test/ghcjvm/rts/WeakCheck.java",
            ],
            "evidence_targets": ["rts-weak-check", "rts-opt-gc-check"],
        },
        {
            "id": "comp-boot-libraries",
            "classification": specified,
            "title": "Boot-library closure (ghc-prim, ghc-bignum, ghc-internal, base), Fingerprint, Typeable, Natural, UnboxedSums, RealFrac rintDouble/rintFloat, __int_encodeFloat",
            "invariants": [],
            "goals": ["Goal 0013", "Goal 0031"],
            "rationale": _specified_rationale(
                ["compiler-boot-closure-services-check", "package-overlay-check"]
            ),
            "evidence_files": [
                "jvm/compiler/test/ghcjvm/compiler/BootClosureServicesCheck.java",
                "tests/boot-closure-services/FingerprintTypeableQual.hs",
                "tests/boot-closure-services/NaturalAndRealFracQual.hs",
                "tests/packages/test_package_overlay_and_scanner.py",
            ],
            "evidence_targets": ["compiler-boot-closure-services-check", "package-overlay-check"],
        },
        {
            "id": "rts-bco-inspect-compact",
            "classification": specified,
            "title": "BCO interpreter, stack/closure inspection (whereFrom#, unpackClosure#), Compact# regions",
            "invariants": [],
            "goals": ["Goal 0014", "Goal 0028"],
            "rationale": _specified_rationale(
                ["compiler-bco-reflection-qual-check", "primops-check"]
            ),
            "evidence_files": [
                "jvm/rts/src/ghcjvm/rts/Bco.java",
                "jvm/rts/src/ghcjvm/rts/WhereFromOps.java",
                "jvm/rts/src/ghcjvm/rts/UnpackClosureOps.java",
                "jvm/rts/src/ghcjvm/rts/CompactRegionOps.java",
                "jvm/rts/test/ghcjvm/rts/BcoCheck.java",
                "jvm/compiler/test/ghcjvm/compiler/BcoAndReflectionQualCheck.java",
            ],
            "evidence_targets": ["compiler-bco-reflection-qual-check", "primops-check"],
        },
        {
            "id": "ffi-c-and-s0-managed",
            "classification": specified,
            "title": "Ordinary C FFI (foreign import ccall, wrapper callbacks via FFM) and S0 JVM-hosted managed services",
            "invariants": ["INV-FFI-001", "INV-FFI-002"],
            "goals": ["Goal 0015", "Goal 0031"],
            "rationale": _specified_rationale(
                ["compiler-ffi-check", "rts-s0-managed-snapshot-check"]
            ),
            "evidence_files": [
                "jvm/compiler/test/ghcjvm/compiler/FFIAdmissionCheck.java",
                "jvm/rts/test/ghcjvm/rts/S0ManagedSnapshotCheck.java",
                "tests/packages/test_package_overlay_and_scanner.py",
            ],
            "evidence_targets": ["compiler-ffi-check", "rts-s0-managed-snapshot-check"],
        },
        {
            "id": "pkg-multi-unit-overlay",
            "classification": specified,
            "title": "Multi-unit package compilation (UnitPaths Z-encoding), recompilation/interface invalidation (Admission.Inconsistent), hs-boot mutual recursion, 60-package overlay",
            "invariants": [],
            "goals": ["Goal 0016", "Goal 0025", "Goal 0026"],
            "rationale": _specified_rationale(
                ["package-overlay-check", "compiler-multi-unit-package-qual-check"]
            ),
            "evidence_files": [
                "jvm/rts/src/ghcjvm/rts/UnitPaths.java",
                "jvm/compiler/test/ghcjvm/compiler/MultiUnitPackageQualCheck.java",
                "packages/status.json",
                "tests/packages/test_package_overlay_and_scanner.py",
            ],
            "evidence_targets": [
                "package-overlay-check",
                "compiler-multi-unit-package-qual-check",
            ],
        },
        {
            "id": "td-primop-edge-cases",
            "classification": target_defined,
            "title": "Target-defined primop edge cases documented in primops/target_defined.json (D-032, D-035)",
            "invariants": ["INV-TEST-002"],
            "goals": [],
            "rationale": (
                "Target-defined (INV-TEST-002): the primop edges in "
                "primops/target_defined.json are JVM-target semantics chosen "
                "and documented by this project, not GHC bugs. D-032 (quot/rem "
                "Java-exception bypass of the explicit stack) and D-035 (array "
                "index edge) are closed defects whose fixes pin the chosen "
                "edge behaviour in executable differential cases."
            ),
            "evidence_files": [
                "primops/target_defined.json",
                "primops/PIN.json",
                "primops/implemented-names.txt",
                "scripts/check_primops.py",
                "DEFECTS.md",
            ],
            "evidence_targets": ["primops-check"],
        },
        {
            "id": "td-unit-path-z-encoding",
            "classification": target_defined,
            "title": "Printable-ASCII unit ID Z-encoding (UnitPaths.modulePrefix) for JVM classfile paths",
            "invariants": [],
            "goals": ["Goal 0016", "Goal 0026"],
            "rationale": (
                "Target-defined: JVM classfiles require printable-ASCII "
                "paths, so unit IDs are Z-encoded by UnitPaths.modulePrefix. "
                "The encoding is exact and round-trippable for the supported "
                "package set; units outside the printable alphabet are "
                "refused at admission rather than mangled silently."
            ),
            "evidence_files": [
                "jvm/rts/src/ghcjvm/rts/UnitPaths.java",
                "jvm/compiler/test/ghcjvm/compiler/MultiUnitPackageQualCheck.java",
            ],
            "evidence_targets": ["compiler-multi-unit-package-qual-check"],
        },
        {
            "id": "id-jvm-physical-gc-timing",
            "classification": impl_dep,
            "title": "Physical host JVM heap reclamation timing vs deterministic explicit Reachability.runPass",
            "invariants": ["INV-HEAP-001", "INV-HEAP-002"],
            "goals": [],
            "rationale": (
                "Implementation-dependent: Haskell semantic reachability is "
                "decided deterministically by the explicit WeakTrace.runPass, "
                "but the physical moment the host JVM reclaims an unreachable "
                "object depends on the collector, heap size, and timing. "
                "RuntimeOptimizationAndGcCheck forces real JVM collections "
                "(observed collectionCount > 0) under each of G1GC, "
                "ParallelGC, and SerialGC and verifies identical computed "
                "runtime state digests across all three collectors; pause "
                "times and collection counts are measured, never pinned."
            ),
            "evidence_files": [
                "jvm/rts/src/ghcjvm/rts/WeakTrace.java",
                "jvm/rts/test/ghcjvm/rts/RuntimeOptimizationAndGcCheck.java",
            ],
            "evidence_targets": ["rts-opt-gc-check"],
        },
        {
            "id": "id-scheduler-interleaving",
            "classification": impl_dep,
            "title": "Multi-capability OS/JVM thread interleaving under non-deterministic concurrency",
            "invariants": ["INV-RTS-001", "INV-RTS-004"],
            "goals": [],
            "rationale": (
                "Implementation-dependent: single-capability semantics are "
                "deterministic and pinned by litmus checks, but the exact "
                "interleaving of runnable fibers across capabilities and OS "
                "threads is owned by the host. Ordering-sensitive claims "
                "hold for every admissible interleaving, never for one "
                "observed schedule."
            ),
            "evidence_files": [
                "jvm/rts/src/ghcjvm/rts/Scheduler.java",
                "jvm/rts/test/ghcjvm/rts/Rc4RealThreadLitmus.java",
            ],
            "evidence_targets": ["rts-wait-litmus"],
        },
        {
            "id": "unsup-arbitrary-java-interop",
            "classification": unsupported,
            "title": "Raw Closure escape or arbitrary Java user interop",
            "invariants": ["INV-COMP-005", "INV-HEAP-005"],
            "goals": [],
            "rationale": (
                "Unsupported boundary: raw Haskell Closure objects must never "
                "escape into arbitrary Java code; only registered roots and "
                "handles may cross. Attempted program-JAR or manifest abuse "
                "is refused with a diagnostic (D-021/D-026/D-034 family)."
            ),
            "evidence_files": [
                "jvm/rts/src/ghcjvm/rts/Linker.java",
                "jvm/rts/test/ghcjvm/rts/JarDuplicateCheck.java",
                "jvm/rts/test/ghcjvm/rts/LinkerStaticAdmissionCheck.java",
                "DEFECTS.md",
            ],
            "evidence_targets": [
                "rts-jar-duplicate-check",
                "rts-linker-static-admission-check",
            ],
        },
        {
            "id": "unsup-java-stackoverflow",
            "classification": unsupported,
            "title": "Using Java StackOverflowError as Haskell stack overflow",
            "invariants": ["INV-STACK-005"],
            "goals": [],
            "rationale": (
                "Unsupported boundary: Haskell stack overflow is reported "
                "through the explicit-stack logical limit "
                "(HsException.STACK_OVERFLOW), never through a caught Java "
                "StackOverflowError. The regression harness grows past the "
                "logical limit to prove the RTS reports it first."
            ),
            "evidence_files": [
                "jvm/rts/src/ghcjvm/rts/Fiber.java",
                "jvm/rts/test/ghcjvm/rts/BlackholeStackOverflowCheck.java",
                "DEFECTS.md",
            ],
            "evidence_targets": ["r3-checks"],
        },
        {
            "id": "unsup-clinit-mutable-caf",
            "classification": unsupported,
            "title": "Using Java <clinit> for mutable/evaluated Haskell CAF state",
            "invariants": ["INV-RTS-003"],
            "goals": [],
            "rationale": (
                "Unsupported boundary: CAF state is owned by the RTS "
                "(CafRegistry with staged link publication), never by Java "
                "class initializers. Generated classes carrying a <clinit> "
                "are refused at load time with a diagnostic."
            ),
            "evidence_files": [
                "backend/runtime/Loader.java",
                "backend/tests/test_loader_door.py",
                "DEFECTS.md",
            ],
            "evidence_targets": ["backend-tests"],
        },
        {
            "id": "unsup-custom-guest-heap",
            "classification": unsupported,
            "title": "Packed custom guest heap / non-JVM physical allocator",
            "invariants": ["INV-HEAP-004"],
            "goals": [],
            "rationale": (
                "Unsupported boundary: physical allocation and reclamation "
                "stay on the host JVM (ordinary objects); compact regions "
                "are managed reservations, not a packed guest heap or custom "
                "collector. A hybrid-design falsification (Goal 0001) plus a "
                "measured alternative and an accepted ADR would be required "
                "to revisit this."
            ),
            "evidence_files": [
                "jvm/rts/src/ghcjvm/rts/CompactRegionOps.java",
                "tests/e2e/test_packaged_haskell_compact.py",
                "DEFECTS.md",
            ],
            "evidence_targets": ["e2e"],
        },
        {
            "id": "unsup-private-rts-cmm-asm",
            "classification": unsupported,
            "title": "Private GHC RTS C headers (Rts.h, StgClosure*), handwritten .cmm, foreign import prim, inline assembly",
            "invariants": ["INV-FFI-003"],
            "goals": [],
            "rationale": (
                "Unsupported boundary: private RTS headers, StgClosure "
                "pointers, handwritten Cmm, foreign import prim, and inline "
                "assembly are never treated as ordinary C FFI. Packages that "
                "need them are classified unsupported-private-rts and the "
                "overlay scanner refuses silent use."
            ),
            "evidence_files": [
                "packages/status.json",
                "tests/packages/test_package_overlay_and_scanner.py",
                "DEFECTS.md",
            ],
            "evidence_targets": ["package-overlay-check"],
        },
    ]


def _qualification_harnesses() -> list[dict]:
    """Qualification harness metadata (INV-TEST-001).

    These harnesses *evaluate* product behavior; they are not product feature
    claims and must never self-evaluate. They live outside ``feature_claims``
    so no harness certifies itself.
    """
    return [
        {
            "id": "qual-multi-gc-and-bench",
            "role": "qualification-harness",
            "title": "Multi-GC (G1GC, ParallelGC, SerialGC) semantic equivalence and explicit-stack trampoline runtime qualification",
            "invariants": [
                "INV-STACK-001",
                "INV-STACK-002",
                "INV-STACK-003",
                "INV-STACK-004",
                "INV-STACK-005",
            ],
            "goals": ["Goal 0017", "Goal 0018"],
            "rationale": (
                "Qualification harness (not a product feature claim): "
                "RuntimeOptimizationAndGcCheck exercises the real RTS "
                "bounded-execution and trampoline mechanics "
                "(Abi.DEFAULT_FUEL, Fiber.fuel, Dispatcher.run) and forces "
                "real JVM collections (collectionCount > 0) under G1GC, "
                "ParallelGC, and SerialGC, verifying identical computed "
                "runtime state digests across all three collectors."
            ),
            "evidence_files": [
                "jvm/rts/test/ghcjvm/rts/RuntimeOptimizationAndGcCheck.java",
                "tests/bench/test_harness_smoke.py",
            ],
            "evidence_targets": ["rts-opt-gc-check", "bench-check"],
        },
    ]


# ---------------------------------------------------------------------------
# Live data readers


def sha256_file(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def read_manifest() -> dict:
    doc = json.loads((ROOT / "sources" / "manifest.json").read_text(encoding="utf-8"))
    by_id = {s["id"]: s for s in doc["sources"]}
    ghc = by_id["ghc-src"]
    jdk = by_id["jdk25"]
    classfile = by_id["jdk-classfile-api"]
    nixpkgs = by_id["nixpkgs"]

    def slim(s: dict) -> dict:
        return {
            "rev": s.get("rev"),
            "ref": s.get("ref"),
            "version": s.get("version"),
            "origin": s.get("origin"),
        }

    return {
        "profile_id": doc["profile_id"],
        "ghc_source": slim(ghc),
        "jdk": slim(jdk),
        "jdk_classfile_api": slim(classfile),
        "nixpkgs": slim(nixpkgs),
    }


def read_ledger_summary() -> dict:
    data = ledger.read(ROOT / "state" / "ghc-testsuite" / "ledger.json")
    # Pass a deterministic static sentinel rather than git_commit(ROOT) so
    # --check remains purely a function of tracked repository file contents and
    # never goes stale across subsequent commits.
    report = ledger.report(data, "STATIC_SNAPSHOT_REFERENCE")
    latest = report["latest"]
    revs = sorted({r["ghc_source_rev"] for r in latest})
    normal = [r for r in latest if r["way"] == "normal"]
    g1 = [r for r in latest if r["way"] == "g1"]
    by_test: dict[tuple[str, str], list[dict]] = {}
    for r in normal:
        by_test.setdefault((r["suite"], r["test"]), []).append(r)
    table = []
    for (suite, test) in sorted(by_test):
        records = by_test[(suite, test)]
        outcomes = sorted(r["outcome"] for r in records)
        distinct = sorted(set(outcomes))
        # PASS only when EVERY latest normal-way record passes; mixed
        # histories are labeled MIXED so carried PASSes never hide failures.
        if len(distinct) > 1:
            representative = "MIXED:" + ",".join(distinct)
        elif distinct[0] == "PASS":
            representative = "PASS"
        else:
            representative = outcomes[0]
        fresh = sorted({r.get("freshness", "") for r in records})
        freshness = fresh[0] if len(fresh) == 1 else "MIXED:" + ",".join(fresh)
        table.append(
            {
                "suite": suite,
                "test": test,
                "latest_outcomes": outcomes,
                "representative": representative,
                "freshness": freshness,
            }
        )
    # Only all-PASS tests count as passing; MIXED rows never do.
    pass_tests = sorted(
        f"{suite}/{test}"
        for (suite, test), records in by_test.items()
        if all(r["outcome"] == "PASS" for r in records)
    )
    freshness_counts: dict[str, int] = {}
    for row in table:
        freshness_counts[row["freshness"]] = freshness_counts.get(row["freshness"], 0) + 1
    return {
        "ghc_source_rev": revs[0] if len(revs) == 1 else revs,
        "ghc_source_rev_distinct": revs,
        "distinct_ghc_source_revs": sorted(
            {e.get("ghc_source_rev", "") for e in data["events"]}
        ),
        "retained_records": report["retained_records"],
        "active_test_way_records": report["active_test_way_records"],
        "known_discovered_normal_attempts": report["known_discovered_normal_attempts"],
        "latest_outcome_counts": report["latest_outcomes_by_recipe_or_unresolved_attempt"],
        "normal_pass_records": sum(1 for r in normal if r["outcome"] == "PASS"),
        "normal_pass_distinct_tests": len(pass_tests),
        "normal_pass_tests": pass_tests,
        "normal_way_table": table,
        "normal_freshness_counts": dict(sorted(freshness_counts.items())),
        "g1_skipped_records": sum(1 for r in g1 if r["outcome"] == "SKIPPED"),
        "g1_skipped_distinct_tests": len({(r["suite"], r["test"]) for r in g1}),
    }


def read_sources_manifest() -> dict:
    """Minimal sources-manifest binding the matrix cross-checks against."""
    doc = json.loads((ROOT / "sources" / "manifest.json").read_text(encoding="utf-8"))
    by_id = {s["id"]: s for s in doc["sources"]}
    return {
        "profile_id": doc["profile_id"],
        "ghc_src_rev": by_id["ghc-src"].get("rev"),
    }


def read_primops() -> dict:
    pin = json.loads((ROOT / "primops" / "PIN.json").read_text(encoding="utf-8"))
    names = [
        line.strip()
        for line in (ROOT / "primops" / "implemented-names.txt").read_text(
            encoding="utf-8"
        ).splitlines()
        if line.strip()
    ]
    target_defined = json.loads(
        (ROOT / "primops" / "target_defined.json").read_text(encoding="utf-8")
    )
    defects = (ROOT / "DEFECTS.md").read_text(encoding="utf-8")
    defect_refs = ["D-032", "D-035"]
    # Note [B3 single-pass closed-defect probe]: the old code rescanned
    # ``DEFECTS.md`` once per referenced defect. One ``findall`` pass
    # collects every closed ``D-NNN`` id; the subset test below gives the
    # identical boolean with one scan.
    closed_defects = set(_CLOSED_DEFECT_RE.findall(defects))
    return {
        "pin_sha256": pin["sha256"],
        "pin_expected_rows": pin["expected_primop_rows"],
        "pin_expected_names": pin["expected_distinct_names"],
        "implemented_names": len(names),
        "target_defined_names": len(target_defined["names"]),
        "target_defined_edge_rows": len(target_defined["edge_rows"]),
        "target_defined_defect_refs": defect_refs,
        "target_defined_defects_closed": all(
            d in closed_defects for d in defect_refs
        ),
    }


def read_packages() -> dict:
    doc = json.loads((ROOT / "packages" / "status.json").read_text(encoding="utf-8"))
    pkgs = doc["packages"]

    def counts(key: str) -> dict[str, int]:
        out: dict[str, int] = {}
        for p in pkgs:
            out[p[key]] = out.get(p[key], 0) + 1
        return dict(sorted(out.items()))

    unsupported = sorted(p["name"] for p in pkgs if p["classification"] == "unsupported-private-rts")
    return {
        "total_packages": len(pkgs),
        "by_category": counts("category"),
        "by_classification": counts("classification"),
        "by_verification_status": counts("verification_status"),
        "unsupported_private_rts": unsupported,
    }


DEFECT_RE = re.compile(r"^- \[(x| )\] \*\*D-(\d+)\*\*", re.M)

#: Closed ``D-NNN`` checkboxes (``read_primops`` target-defined gate).
_CLOSED_DEFECT_RE = re.compile(r"^- \[x\] \*\*(D-\d+)\*\*", re.M)

#: Makefile target definition lines. ``CHECKS :=`` and other ``:=`` variable
#: assignments must NOT match: the colon must not be followed by ``=``.
TARGET_RE = re.compile(r"^([A-Za-z0-9_][A-Za-z0-9_.-]*)\s*:(?![=])")


def read_defects() -> dict:
    text = (ROOT / "DEFECTS.md").read_text(encoding="utf-8")
    status: dict[int, bool] = {}
    for mark, num in DEFECT_RE.findall(text):
        status[int(num)] = mark == "x" and status.get(int(num), True)
    # Uncapped: every D-NNN checkbox item parses; the floor (48) is checked
    # by validate_matrix, never by silently capping the range here.
    top = max(status) if status else 0
    expected = set(range(1, top + 1))
    missing = sorted(expected - set(status))
    open_items = sorted(n for n, closed in status.items() if not closed)
    return {
        "total_tracked": len(expected),
        "closed": sum(1 for n in expected if status.get(n) is True),
        "missing": missing,
        "open": open_items,
        "all_closed": not missing and not open_items,
    }


def makefile_targets() -> set[str]:
    targets: set[str] = set()
    for line in (ROOT / "Makefile").read_text(encoding="utf-8").splitlines():
        m = TARGET_RE.match(line)
        if m:
            targets.add(m.group(1))
    return targets


def _hashed_claim(claim: dict, targets: set[str]) -> dict:
    files = []
    for rel in claim["evidence_files"]:
        path = ROOT / rel
        files.append(
            {"path": rel, "sha256": sha256_file(path) if path.is_file() else None}
        )
    missing_targets = [t for t in claim["evidence_targets"] if t not in targets]
    out = {
        "id": claim["id"],
        "title": claim["title"],
        "invariants": claim["invariants"],
        "goals": claim["goals"],
        "rationale": claim["rationale"],
        "evidence_files": files,
        "evidence_targets": claim["evidence_targets"],
        "missing_targets": missing_targets,
    }
    if "classification" in claim:
        out["classification"] = claim["classification"]
    if "role" in claim:
        out["role"] = claim["role"]
    return out


def build_matrix() -> dict:
    manifest = read_manifest()
    upstream = read_ledger_summary()
    primops = read_primops()
    packages = read_packages()
    defects = read_defects()
    targets = makefile_targets()
    claims = [_hashed_claim(claim, targets) for claim in _claims()]
    harnesses = [_hashed_claim(harness, targets) for harness in _qualification_harnesses()]
    by_class: dict[str, int] = {}
    for claim in claims:
        by_class[claim["classification"]] = by_class.get(claim["classification"], 0) + 1
    return {
        "spec": SPEC_VERSION,
        "generator": "scripts/generate_support_matrix.py (machine-generated from live repository data; no wall-clock timestamps)",
        "provenance": manifest,
        "sources_manifest": read_sources_manifest(),
        "upstream_conformance": upstream,
        "primops": primops,
        "packages": packages,
        "defects": defects,
        "feature_claims": claims,
        "claim_counts_by_classification": by_class,
        "qualification_harnesses": harnesses,
    }


def render_markdown(doc: dict) -> str:
    prov = doc["provenance"]
    up = doc["upstream_conformance"]
    primops = doc["primops"]
    pkgs = doc["packages"]
    defects = doc["defects"]
    lines = [
        "# Support & Known-Limit Claim Matrix (Goal 0017)",
        "",
        "Machine-generated by `scripts/generate_support_matrix.py` from live",
        "repository data. No wall-clock timestamps: every number below is",
        "recomputed from the tree on each run, and `--check` refuses reports",
        "that differ byte-for-byte from fresh output.",
        "",
        "## Provenance",
        "",
        f"- GHC source profile: `{prov['profile_id']}`",
        f"- GHC source rev: `{prov['ghc_source']['rev']}` ({prov['ghc_source']['origin']})",
        f"- JDK pin: `{prov['jdk']['version']}` rev `{prov['jdk']['rev']}`",
        f"- Class-File API: JDK `{prov['jdk_classfile_api']['version']}`",
        f"- nixpkgs rev: `{prov['nixpkgs']['rev']}`",
        "",
        "## Upstream GHC testsuite conformance",
        "",
        f"- ghc_source_rev: `{up['ghc_source_rev']}`",
        f"- distinct_ghc_source_revs: `{json.dumps(up['distinct_ghc_source_revs'])}`",
        f"- retained_records: `{up['retained_records']}`, "
        f"active_test_way_records: `{up['active_test_way_records']}`",
        f"- normal-way PASS records: `{up['normal_pass_records']}` "
        f"across `{up['normal_pass_distinct_tests']}` distinct (suite, test) pairs "
        f"(all-PASS only; MIXED histories never count)",
        f"- normal-way freshness: "
        f"`{json.dumps(up['normal_freshness_counts'], sort_keys=True)}`",
        f"- g1 SKIPPED records: `{up['g1_skipped_records']}` "
        f"across `{up['g1_skipped_distinct_tests']}` distinct (suite, test) pairs",
        f"- latest outcome counts: `{json.dumps(up['latest_outcome_counts'], sort_keys=True)}`",
        "",
        "### Latest normal-way outcomes (per test)",
        "",
        "Carried/stale historical ledger records are labeled as such in the "
        "Freshness column per INV-TEST-002; they are never presented as "
        "current product evidence.",
        "",
        "| suite | test | latest outcomes | representative | freshness |",
        "|---|---|---|---|---|",
    ]
    for row in up["normal_way_table"]:
        lines.append(
            f"| {row['suite']} | {row['test']} | "
            f"{', '.join(row['latest_outcomes'])} | {row['representative']} "
            f"| {row['freshness']} |"
        )
    lines += [
        "",
        "## Primops",
        "",
        f"- pinned table sha256: `{primops['pin_sha256']}` "
        f"(rows `{primops['pin_expected_rows']}`, names `{primops['pin_expected_names']}`)",
        f"- implemented names: `{primops['implemented_names']}`",
        f"- target-defined names: `{primops['target_defined_names']}`, "
        f"edge rows: `{primops['target_defined_edge_rows']}` "
        f"(defects {', '.join(primops['target_defined_defect_refs'])}, "
        f"closed: `{primops['target_defined_defects_closed']}`)",
        "",
        "## Package overlay",
        "",
        f"- total packages: `{pkgs['total_packages']}`",
        f"- by category: `{json.dumps(pkgs['by_category'], sort_keys=True)}`",
        f"- by classification: `{json.dumps(pkgs['by_classification'], sort_keys=True)}`",
        f"- by verification_status: "
        f"`{json.dumps(pkgs['by_verification_status'], sort_keys=True)}`",
        f"- unsupported-private-rts: `{', '.join(pkgs['unsupported_private_rts'])}`",
        "",
        "## Defects",
        "",
        f"- tracked D-001..D-{defects['total_tracked']:03d}: `{defects['total_tracked']}`, "
        f"closed: `{defects['closed']}`, "
        f"missing: `{defects['missing']}`, open: `{defects['open']}`",
        "",
        "## Feature claims",
        "",
        "| id | classification | evidence targets |",
        "|---|---|---|",
    ]
    for claim in doc["feature_claims"]:
        lines.append(
            f"| {claim['id']} | {claim['classification']} | "
            f"{', '.join(claim['evidence_targets'])} |"
        )
    lines += [""]
    for claim in doc["feature_claims"]:
        lines += [
            f"### {claim['id']} ({claim['classification']})",
            "",
            claim["title"],
            "",
            f"- invariants: `{', '.join(claim['invariants']) if claim['invariants'] else '---'}`",
            f"- goals: `{', '.join(claim['goals']) if claim['goals'] else '---'}`",
            f"- rationale: {claim['rationale']}",
            "- evidence files:",
        ]
        for f in claim["evidence_files"]:
            lines.append(f"  - `{f['path']}` sha256:`{f['sha256']}`")
        lines += [
            f"- evidence targets: `{', '.join(claim['evidence_targets'])}`",
            "",
        ]
    lines += [
        "## Qualification harnesses (INV-TEST-001: evaluate, never self-certify)",
        "",
    ]
    for harness in doc.get("qualification_harnesses", []):
        lines += [
            f"### {harness['id']} ({harness.get('role', 'qualification-harness')})",
            "",
            harness["title"],
            "",
            f"- invariants: `{', '.join(harness['invariants']) if harness['invariants'] else '---'}`",
            f"- goals: `{', '.join(harness['goals']) if harness['goals'] else '---'}`",
            f"- rationale: {harness['rationale']}",
            "- evidence files:",
        ]
        for f in harness["evidence_files"]:
            lines.append(f"  - `{f['path']}` sha256:`{f['sha256']}`")
        lines += [
            f"- evidence targets: `{', '.join(harness['evidence_targets'])}`",
            "",
        ]
    return "\n".join(lines)


EXPECTED_CLAIM_COUNTS = {
    "specified": 11,
    "target-defined": 2,
    "implementation-dependent": 2,
    "unsupported": 5,
}

SPECIFIED_RATIONALE_PREFIX = "Specified product surface: verified by executable gate target(s) "


def validate_matrix(doc: dict) -> list[str]:
    problems: list[str] = []
    for section in (
        "provenance",
        "sources_manifest",
        "upstream_conformance",
        "primops",
        "packages",
        "defects",
        "feature_claims",
        "qualification_harnesses",
    ):
        if section not in doc:
            problems.append(f"missing section: {section}")
    if problems:
        return problems
    targets = makefile_targets()
    for claim in doc["feature_claims"] + doc["qualification_harnesses"]:
        if not claim.get("rationale"):
            problems.append(f"{claim.get('id')}: missing classification rationale")
        for f in claim.get("evidence_files", []):
            path = ROOT / f["path"]
            if not path.is_file():
                problems.append(f"{claim['id']}: missing evidence file {f['path']}")
            elif sha256_file(path) != f["sha256"]:
                problems.append(f"{claim['id']}: stale sha256 for {f['path']}")
        for t in claim.get("evidence_targets", []):
            if t not in targets:
                problems.append(f"{claim['id']}: unknown Makefile target {t}")
    # Product claim shape: exactly 20 claims in the pinned distribution, and
    # every specified rationale names its executable evidence (INV-TEST-002).
    counts: dict[str, int] = {}
    for claim in doc["feature_claims"]:
        counts[claim["classification"]] = counts.get(claim["classification"], 0) + 1
        if claim["classification"] == "specified" and not claim.get(
            "rationale", ""
        ).startswith(SPECIFIED_RATIONALE_PREFIX):
            problems.append(f"{claim['id']}: specified rationale must name gate targets")
    if counts != EXPECTED_CLAIM_COUNTS:
        problems.append(f"claim distribution {counts} != {EXPECTED_CLAIM_COUNTS}")
    if len(doc["feature_claims"]) != 20:
        problems.append(
            f"feature_claims has {len(doc['feature_claims'])} entries, want 20"
        )
    harness_ids = [h["id"] for h in doc["qualification_harnesses"]]
    if "qual-multi-gc-and-bench" not in harness_ids:
        problems.append("qualification_harnesses is missing qual-multi-gc-and-bench")
    if any(c["id"] == "qual-multi-gc-and-bench" for c in doc["feature_claims"]):
        problems.append("qual-multi-gc-and-bench must not be a product feature_claim")
    # Defect floor: the uncapped parser must see at least D-001..D-048, all
    # closed, none open. A weakened checklist fails closed here.
    defects = doc.get("defects", {})
    if defects.get("total_tracked", 0) < 48:
        problems.append(
            f"defects track only {defects.get('total_tracked', 0)} items, want >= 48"
        )
    if not defects.get("all_closed") or (defects.get("open", [None]) != []):
        problems.append(f"defects not all closed: open={defects.get('open')}")
    # Target-defined edges pin their closed defects.
    if not doc.get("primops", {}).get("target_defined_defects_closed"):
        problems.append("primops target-defined defects are not all closed")
    # Ledger/manifest revision binding: the matrix's upstream revision must be
    # exactly the pinned manifest revision, with no mixed history.
    up = doc.get("upstream_conformance", {})
    sm = doc.get("sources_manifest", {})
    if up.get("ghc_source_rev") != sm.get("ghc_src_rev"):
        problems.append(
            f"ghc_source_rev {up.get('ghc_source_rev')} != manifest {sm.get('ghc_src_rev')}"
        )
    if up.get("distinct_ghc_source_revs") != [sm.get("ghc_src_rev")]:
        problems.append(
            f"distinct_ghc_source_revs {up.get('distinct_ghc_source_revs')} "
            f"!= [{sm.get('ghc_src_rev')}]"
        )
    # Freshness labeling (INV-TEST-002): every normal-way row carries a
    # non-empty freshness string, and no MIXED row counts as passing.
    passing = set(up.get("normal_pass_tests", []))
    for row in up.get("normal_way_table", []):
        fresh = row.get("freshness", "")
        if not isinstance(fresh, str) or not fresh:
            problems.append(
                f"{row.get('suite')}/{row.get('test')}: missing freshness label"
            )
        rep = row.get("representative", "")
        if (
            isinstance(rep, str)
            and rep.startswith("MIXED:")
            and f"{row.get('suite')}/{row.get('test')}" in passing
        ):
            problems.append(
                f"{row.get('suite')}/{row.get('test')}: MIXED row counted as passing"
            )
    return problems


def check_reports() -> list[str]:
    problems: list[str] = []
    if not JSON_PATH.is_file():
        problems.append(f"missing {JSON_PATH.relative_to(ROOT)}")
    if not MD_PATH.is_file():
        problems.append(f"missing {MD_PATH.relative_to(ROOT)}")
    if problems:
        return problems
    fresh = build_matrix()
    fresh_json = json.dumps(fresh, indent=2, sort_keys=True) + "\n"
    fresh_md = render_markdown(fresh)
    if JSON_PATH.read_text(encoding="utf-8") != fresh_json:
        problems.append("support-matrix.json differs from freshly generated output")
    if MD_PATH.read_text(encoding="utf-8") != fresh_md:
        problems.append("SUPPORT-MATRIX.md differs from freshly generated output")
    if problems:
        return problems
    doc = json.loads(JSON_PATH.read_text(encoding="utf-8"))
    problems.extend(validate_matrix(doc))
    return problems


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    group = parser.add_mutually_exclusive_group(required=True)
    group.add_argument("--write", action="store_true", help="regenerate both reports")
    group.add_argument("--check", action="store_true", help="verify reports byte-for-byte")
    args = parser.parse_args(argv)
    if args.write:
        doc = build_matrix()
        problems = validate_matrix(doc)
        if problems:
            for p in problems:
                print(f"generate_support_matrix: {p}", file=sys.stderr)
            return 1
        JSON_PATH.parent.mkdir(parents=True, exist_ok=True)
        JSON_PATH.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n", encoding="utf-8")
        MD_PATH.write_text(render_markdown(doc), encoding="utf-8")
        print(f"wrote {JSON_PATH.relative_to(ROOT)}")
        print(f"wrote {MD_PATH.relative_to(ROOT)}")
        return 0
    problems = check_reports()
    for p in problems:
        print(f"generate_support_matrix --check: {p}", file=sys.stderr)
    if not problems:
        print("generate_support_matrix --check: OK")
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(main())

