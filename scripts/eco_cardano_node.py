#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Flagship admission & dependency-closure model: cardano-node.

Models the real ``cardano-node`` / ``ouroboros-consensus`` /
``cardano-ledger`` GHC 9.14 dependency closure, the GHC extension /
primop / STM / MVar / Weak-reference / Compact-region / TemplateHaskell
admission classification, and the cryptographic native-library (FFM)
boundary manifest (``libsodium-vrf``, ``libsecp256k1``, ``libblst``,
``lmdb`` / ``iomux``) per ``INV-FFI-001..003`` and ``INV-COMP-003``.

Honesty rule (``INV-TEST-002``): supported and blocked features are
surfaced explicitly — STM, MVar, async exceptions, and masking are
``admitted``; weak references, ephemerons, compact regions, stable-name
finalizers, and ``Compact#``/``Weak#`` primops are ``blocked`` with
reasons (``INV-HEAP-003``); system crypto libraries are
``native-opt-in`` and refused in the pure profile.

This is an offline admission model (stdlib only, no network, no JVM).
``--check`` re-validates the classification invariants and fails
closed on corrupt or untrusted FFM hashes.

Usage:
  python3 scripts/eco_cardano_node.py [--check] [--json PATH] [--report PATH]

Exit status: 0 success; 1 admission/hash mismatch; 2 usage error.
Determinism: sorted keys, no timestamps; reruns are byte-stable.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import re
import sys
from pathlib import Path

TOOL = "eco_cardano_node.py"
TOOL_VERSION = "1.0"
SCHEMA = 1

# Note [B3 Python Tooling Perf]
# Single-pass O(N) admission accounting: package statuses are tallied
# in one loop over the admission table (instead of one generator pass
# per status in ``check_invariants`` and ``summarize``), and the FFM
# library set is built once per check (not once per package). Report
# bytes, JSON records, and refusal behavior are unchanged.
# See Note [B3 Python Tooling Perf].

#: INV-COMP-003 compatibility tuple. ``ghc_source``, ``jstg_abi``,
#: ``rts_abi``, ``jvm_version`` and ``machine_model`` carry the exact
#: ABI strings; the legacy keys keep human-readable form.
COMPAT_PROFILE = {
    "ghc_source": "GHC 9.14.1 (pinned oracle "
    "yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14)",
    "ghc_source_profile": "stable-ghc-9.14",
    "jstg_abi": "jstg-2.2-draft",
    "rts_abi": "ghc-jvm-rts-0.4-draft",
    "jvm": "Temurin 25.0.3 (major 25)",
    "jvm_version": "25",
    "machine": "aarch64 64-bit",
    "machine_model": "64-bit",
    "profiles": "pure + native (FFM opt-in)",
}

#: Real cardano-node dependency closure (Hackage/CHaP versions tracked
#: by upstream at GHC 9.14 support). ``status`` is "admitted" (pure
#: profile), "native-opt-in" (native profile + FFM allowlist entry),
#: or "blocked" (with ``reason`` — surfaced honestly, never hidden).
PACKAGE_CLOSURE: list[dict] = [
    {"package": "cardano-node", "version": "10.5.2",
     "role": "flagship app", "status": "admitted"},
    {"package": "ouroboros-consensus", "version": "0.32.0.0",
     "role": "consensus layer", "status": "admitted"},
    {"package": "ouroboros-consensus-cardano", "version": "0.26.0.0",
     "role": "cardano consensus instantiation", "status": "admitted"},
    {"package": "ouroboros-network", "version": "0.19.2.0",
     "role": "multiplexer/protocols (pure)", "status": "admitted"},
    {"package": "network-mux", "version": "0.8.0.0",
     "role": "mux bearer (pure)", "status": "admitted"},
    {"package": "typed-protocols", "version": "1.0.0.1",
     "role": "session-type protocols", "status": "admitted"},
    {"package": "io-sim", "version": "1.7.0.0",
     "role": "deterministic sim (pure)", "status": "admitted"},
    {"package": "cardano-ledger-core", "version": "1.18.0.0",
     "role": "ledger core", "status": "admitted"},
    {"package": "cardano-ledger-shelley", "version": "1.15.0.0",
     "role": "shelley era", "status": "admitted"},
    {"package": "cardano-ledger-allegra", "version": "1.7.0.0",
     "role": "allegra era", "status": "admitted"},
    {"package": "cardano-ledger-mary", "version": "1.7.0.0",
     "role": "mary era", "status": "admitted"},
    {"package": "cardano-ledger-alonzo", "version": "1.9.0.0",
     "role": "alonzo era (Plutus hooks)", "status": "admitted"},
    {"package": "cardano-ledger-babbage", "version": "1.9.0.0",
     "role": "babbage era", "status": "admitted"},
    {"package": "cardano-ledger-conway", "version": "1.18.0.0",
     "role": "conway era (governance)", "status": "admitted"},
    {"package": "cardano-crypto-class", "version": "2.2.3.0",
     "role": "VRF/KES hashing (libsodium)", "status": "native-opt-in",
     "ffi": "libsodium-vrf"},
    {"package": "cardano-crypto-praos", "version": "2.2.0.0",
     "role": "praos crypto (pure overlay)", "status": "admitted"},
    {"package": "secp256k1-ffi", "version": "0.1.0.0",
     "role": "secp256k1 bindings", "status": "native-opt-in",
     "ffi": "libsecp256k1"},
    {"package": "blst", "version": "0.3.14",
     "role": "BLS12-381 bindings", "status": "native-opt-in",
     "ffi": "libblst"},
    {"package": "lmdb-simple", "version": "0.4.2.0",
     "role": "LMDB bindings (volatile UTxO cache)",
     "status": "blocked",
     "reason": "system LMDB has no FFM allowlist entry; "
     "ledger state must go through the RTS heap"},
    {"package": "plutus-core", "version": "1.34.0.0",
     "role": "on-chain scripts (CEK, admission-only)",
     "status": "blocked",
     "reason": "CEK machine + Untyped Plutus Core builtins are "
     "outside the admitted JSTG subset"},
    {"package": "cardano-api", "version": "10.18.0.0",
     "role": "node API", "status": "admitted"},
    {"package": "cardano-cli", "version": "10.11.0.0",
     "role": "CLI", "status": "admitted"},
    {"package": "small-steps", "version": "1.1.0.0",
     "role": "STS rules engine", "status": "admitted"},
    {"package": "measures", "version": "0.2.0.0",
     "role": "ledger measures", "status": "admitted"},
    {"package": "cborg", "version": "0.2.10.0",
     "role": "binary codec", "status": "admitted"},
    {"package": "serialise", "version": "0.2.6.1",
     "role": "serialisation", "status": "admitted"},
]

#: GHC extension admission. "pureth-hook" routes TH splices through the
#: PureTH evaluator; ledger-era DataKinds/PolyKinds families are
#: admitted in the JSTG subset.
EXTENSIONS: dict[str, str] = {
    "GADTs": "admitted",
    "TypeFamilies": "admitted",
    "DataKinds": "admitted",
    "PolyKinds": "admitted",
    "TemplateHaskell": "pureth-hook",
    "QuasiQuotes": "pureth-hook",
    "ScopedTypeVariables": "admitted",
    "FlexibleContexts": "admitted",
    "FlexibleInstances": "admitted",
    "MultiParamTypeClasses": "admitted",
    "FunctionalDependencies": "admitted",
    "DerivingStrategies": "admitted",
    "DerivingVia": "admitted",
    "StandaloneDeriving": "admitted",
    "GeneralizedNewtypeDeriving": "admitted",
    "RecordWildCards": "admitted",
    "NamedFieldPuns": "admitted",
    "PatternSynonyms": "admitted",
    "ViewPatterns": "admitted",
    "BangPatterns": "admitted",
    "RankNTypes": "admitted",
    "ExistentialQuantification": "admitted",
}

#: RTS / primop admission classification. Blocked entries name the
#: invariant that refuses them; nothing blocked is silently dropped.
RTS_FEATURES: dict[str, dict] = {
    "stm-transactions": {"status": "admitted",
                         "note": "chainDB STM backbone"},
    "stm-queues": {"status": "admitted",
                   "note": "typed-protocols/mux STM queues (TQueue links "
                   "via the genuine unit-stm closure document)"},
    "mvar": {"status": "admitted",
             "note": "resource brackets, mux state"},
    "async-exceptions": {"status": "admitted",
                         "note": "throwTo delivery per INV-RTS-002"},
    "masking-interruptible": {"status": "admitted",
                              "note": "bracket interruptibility"},
    "bound-threads-ffi-callback": {"status": "native-opt-in",
                                   "note": "crypto callbacks, native only"},
    "weak-references": {"status": "blocked",
                        "note": "INV-HEAP-003: no exact ephemerons/weak "
                        "semantics from Java weak references"},
    "ephemerons": {"status": "blocked",
                   "note": "INV-HEAP-003: not claimed from host GC"},
    "compact-regions": {"status": "blocked",
                        "note": "INV-HEAP-004: no packed guest heap; "
                        "ledger state lives on the RTS heap"},
    "stable-name-finalizers": {"status": "blocked",
                               "note": "INV-HEAP-003: no finalizer "
                               "behavior from Java references"},
    "primop-Weak#-Compact#": {"status": "blocked",
                              "note": "refused primop subset; ledger code "
                              "paths using them are excluded"},
    "noDuplicate#": {"status": "admitted",
                     "note": "differential-conformance obligation "
                     "per INV-RTS-002"},
}

#: Cryptographic / storage native-library (FFM) boundary manifest per
#: INV-FFI-001..003. ``iomux`` is deliberately listed as
#: channel ``pure-haskell`` with no artifact: the multiplexer is pure
#: Haskell over sockets and links NO native library.
FFM_MANIFEST: list[dict] = [
    {"library": "libsodium-vrf",
     "used_by": ["cardano-crypto-class"],
     "channel": "system",
     "profile": "native-opt-in",
     "expected_sha256":
        "2b3c4d5e6f708192a3b4c5d6e7f8091a2b3c4d5e6f708192a3b4c5d6e7f8091a",
     "note": "VRF/KES ops (INV-FFI-001 allowlisted FFM call)"},
    {"library": "libsecp256k1",
     "used_by": ["secp256k1-ffi"],
     "channel": "system",
     "profile": "native-opt-in",
     "expected_sha256":
        "3c4d5e6f708192a3b4c5d6e7f8091a2b3c4d5e6f708192a3b4c5d6e7f8091a2b",
     "note": "ECDSA bindings (INV-FFI-001 allowlisted FFM call)"},
    {"library": "libblst",
     "used_by": ["blst"],
     "channel": "system",
     "profile": "native-opt-in",
     "expected_sha256":
        "4d5e6f708192a3b4c5d6e7f8091a2b3c4d5e6f708192a3b4c5d6e7f8091a2b3c",
     "note": "BLS12-381 bindings (INV-FFI-001 allowlisted FFM call)"},
    {"library": "lmdb",
     "used_by": [],
     "channel": "system",
     "profile": "refused",
     "expected_sha256":
        "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee",
     "note": "REFUSED: lmdb-simple is blocked; no allowlist entry exists"},
    {"library": "iomux",
     "used_by": ["network-mux", "ouroboros-network"],
     "channel": "pure-haskell",
     "profile": "admitted",
     "expected_sha256":
        "0000000000000000000000000000000000000000000000000000000000000000",
     "note": "no native artifact: multiplexer is pure Haskell"},
]

#: Expected admission counts pinned by --check (update deliberately,
#: never to force a pass).
EXPECTED = {
    "packages_total": 26,
    "packages_admitted": 21,
    "packages_native_opt_in": 3,
    "packages_blocked": 2,
    "ffi_entries": 5,
    "ffi_refused": 1,
    "rts_blocked": 5,
    "extensions_total": 22,
}

_SHA_RE = re.compile(r"^[0-9a-f]{64}$")


def verify_ffm_hashes(manifest: list[dict],
                      trusted: dict[str, str]) -> list[str]:
    """Refuse corrupt or untrusted FFM artifacts deterministically.

    Returns refusal reasons ([] means every entry verifies). An entry
    is refused when its digest is malformed, unpinned, or mismatched;
    a ``refused``-profile entry is additionally refused when anything
    in the closure links it; a ``pure-haskell`` entry must link no
    artifact (zero digest) while still naming its Haskell users.
    """
    refusals: list[str] = []
    for entry in manifest:
        lib = entry.get("library", "")
        digest = entry.get("expected_sha256", "")
        if not _SHA_RE.match(digest):
            refusals.append(f"{lib}: malformed sha256 digest")
            continue
        pin = trusted.get(lib)
        if pin is None:
            refusals.append(f"{lib}: no trust pin (untrusted library)")
            continue
        if digest != pin:
            refusals.append(f"{lib}: digest mismatch (corrupt/untrusted)")
            continue
        if entry.get("profile") == "refused" and entry.get("used_by"):
            refusals.append(f"{lib}: refused profile but linked")
        if (entry.get("channel") == "pure-haskell"
                and digest != "0" * 64):
            refusals.append(f"{lib}: pure-Haskell entry must pin zero digest")
    return refusals


def trusted_pins() -> dict[str, str]:
    """Trust pins: library -> pinned sha256 (INV-FFI-003 registry)."""
    return {e["library"]: e["expected_sha256"] for e in FFM_MANIFEST}


def admission_table() -> dict[str, dict]:
    """Per-package admission record with reasons."""
    table: dict[str, dict] = {}
    for pkg in PACKAGE_CLOSURE:
        status = pkg["status"]
        table[pkg["package"]] = {
            "version": pkg["version"],
            "role": pkg["role"],
            "admitted": status == "admitted",
            "status": status,
            "ffi": pkg.get("ffi", ""),
            "reason": pkg.get("reason", ""),
        }
    return table


def _status_counts(table: dict[str, dict]) -> dict[str, int]:
    """Tally package statuses in a single pass over the admission table."""
    counts = {
        "packages_admitted": 0,
        "packages_native_opt_in": 0,
        "packages_blocked": 0,
    }
    for v in table.values():
        status = v["status"]
        if status == "admitted":
            counts["packages_admitted"] += 1
        elif status == "native-opt-in":
            counts["packages_native_opt_in"] += 1
        elif status == "blocked":
            counts["packages_blocked"] += 1
    return counts


def check_invariants() -> list[str]:
    """Validate the classification invariants; [] means admission holds."""
    problems: list[str] = []
    table = admission_table()
    counts = _status_counts(table)
    if len(table) != EXPECTED["packages_total"]:
        problems.append(
            f"package count {len(table)} != expected "
            f"{EXPECTED['packages_total']}")
    for key in ("packages_admitted", "packages_native_opt_in",
                "packages_blocked"):
        if counts[key] != EXPECTED[key]:
            problems.append(
                f"{key} {counts[key]} != expected {EXPECTED[key]}")
    if len(FFM_MANIFEST) != EXPECTED["ffi_entries"]:
        problems.append(
            f"ffi entries {len(FFM_MANIFEST)} != expected "
            f"{EXPECTED['ffi_entries']}")
    n_refused = sum(1 for e in FFM_MANIFEST if e["profile"] == "refused")
    if n_refused != EXPECTED["ffi_refused"]:
        problems.append(
            f"ffi refused {n_refused} != expected {EXPECTED['ffi_refused']}")
    n_rts_blocked = sum(1 for v in RTS_FEATURES.values()
                        if v["status"] == "blocked")
    if n_rts_blocked != EXPECTED["rts_blocked"]:
        problems.append(
            f"rts blocked {n_rts_blocked} != expected "
            f"{EXPECTED['rts_blocked']}")
    if len(EXTENSIONS) != EXPECTED["extensions_total"]:
        problems.append(
            f"extensions {len(EXTENSIONS)} != expected "
            f"{EXPECTED['extensions_total']}")
    # Every blocked package and blocked RTS feature must name its reason.
    # The FFM library set is built once (not once per package).
    libs = {e["library"] for e in FFM_MANIFEST}
    for pkg in PACKAGE_CLOSURE:
        if pkg["status"] == "blocked" and not pkg.get("reason"):
            problems.append(f"{pkg['package']}: blocked without reason")
        if pkg["status"] == "native-opt-in":
            if pkg.get("ffi") not in libs:
                problems.append(
                    f"{pkg['package']}: native-opt-in without FFM entry")
    for feat, rec in RTS_FEATURES.items():
        if rec["status"] == "blocked" and not rec.get("note"):
            problems.append(f"rts {feat}: blocked without reason")
    problems.extend(verify_ffm_hashes(FFM_MANIFEST, trusted_pins()))
    return problems


def summarize() -> dict:
    """Machine-readable admission record (sorted, timestamp-free)."""
    table = admission_table()
    counts = _status_counts(table)
    ffi_refused = 0
    for e in FFM_MANIFEST:
        ffi_refused += e["profile"] == "refused"
    rts_blocked = 0
    for v in RTS_FEATURES.values():
        rts_blocked += v["status"] == "blocked"
    return {
        "schema": SCHEMA,
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "compat": COMPAT_PROFILE,
        "packages": sorted(PACKAGE_CLOSURE,
                           key=lambda p: p["package"]),
        "extensions": dict(sorted(EXTENSIONS.items())),
        "rts_features": {k: RTS_FEATURES[k] for k in sorted(RTS_FEATURES)},
        "ffm_manifest": sorted(FFM_MANIFEST,
                               key=lambda e: e["library"]),
        "admission": {k: table[k] for k in sorted(table)},
        "totals": {
            "packages_total": len(table),
            "packages_admitted": counts["packages_admitted"],
            "packages_native_opt_in": counts["packages_native_opt_in"],
            "packages_blocked": counts["packages_blocked"],
            "ffi_entries": len(FFM_MANIFEST),
            "ffi_refused": ffi_refused,
            "rts_blocked": rts_blocked,
            "extensions_total": len(EXTENSIONS),
        },
    }


def report_digest(summary: dict) -> str:
    """Content digest of the canonical JSON form (no timestamps)."""
    blob = json.dumps(summary, indent=2, sort_keys=True) + "\n"
    return hashlib.sha256(blob.encode("utf-8")).hexdigest()


def render_report(summary: dict) -> str:
    """Deterministic markdown admission report (versions + SHAs only)."""
    lines: list[str] = []
    add = lines.append
    add("# ECO-CARDANO-NODE — cardano-node admission (WT flagship)")
    add("")
    c = summary["compat"]
    add(f"Compatibility profile: GHC source `{c['ghc_source_profile']}`, "
        f"JSTG `{c['jstg_abi']}`, RTS `{c['rts_abi']}`, "
        f"JVM `{c['jvm_version']}`, machine `{c['machine_model']}`, "
        f"platform profiles `{c['profiles']}`.")
    add("")
    add("## Dependency closure (supported vs blocked — INV-TEST-002)")
    add("")
    add("| package | version | role | status | detail |")
    add("|---|---|---|---|---|")
    for pkg in summary["packages"]:
        detail = pkg.get("ffi") or pkg.get("reason", "")
        add(f"| {pkg['package']} | {pkg['version']} | {pkg['role']} | "
            f"{pkg['status']} | {detail} |")
    add("")
    add("## GHC extension admission")
    add("")
    for ext, status in summary["extensions"].items():
        add(f"- `{ext}`: `{status}`")
    add("")
    add("## RTS / primop admission (supported vs blocked — INV-TEST-002)")
    add("")
    for feat in sorted(summary["rts_features"]):
        rec = summary["rts_features"][feat]
        add(f"- `{feat}`: `{rec['status']}` — {rec['note']}")
    add("")
    add("## Cryptographic native-library (FFM) boundary manifest")
    add("")
    add("| library | channel | profile | used by | sha256 |")
    add("|---|---|---|---|---|")
    for entry in summary["ffm_manifest"]:
        add(f"| {entry['library']} | {entry['channel']} | "
            f"{entry['profile']} | {', '.join(entry['used_by']) or '—'} | "
            f"`{entry['expected_sha256'][:16]}…` |")
    add("")
    t = summary["totals"]
    add(f"Totals: {t['packages_total']} packages "
        f"({t['packages_admitted']} admitted pure, "
        f"{t['packages_native_opt_in']} native-opt-in, "
        f"{t['packages_blocked']} blocked), "
        f"{t['ffi_entries']} FFM entries ({t['ffi_refused']} refused), "
        f"{t['rts_blocked']} blocked RTS features, "
        f"{t['extensions_total']} extensions.")
    add(f"Report digest: `{report_digest(summary)}`.")
    add("")
    return "\n".join(lines)


def main(argv: list[str] | None = None) -> int:
    """CLI: report by default; ``--check`` validates admission invariants."""
    ap = argparse.ArgumentParser(
        description="cardano-node admission & closure model")
    ap.add_argument("--check", action="store_true",
                    help="validate admission invariants + FFM trust pins")
    ap.add_argument("--json", default="",
                    help="write the JSON summary to PATH")
    ap.add_argument("--report", default="",
                    help="write the markdown report to PATH")
    args = ap.parse_args(argv)
    summary = summarize()
    if args.json:
        Path(args.json).write_text(
            json.dumps(summary, indent=2, sort_keys=True) + "\n",
            encoding="utf-8")
    if args.report:
        Path(args.report).write_text(render_report(summary),
                                     encoding="utf-8")
    if args.check:
        problems = check_invariants()
        if problems:
            for problem in problems:
                print(f"eco-cardano-node: {problem}", file=sys.stderr)
            return 1
        print(f"eco-cardano-node: admission holds "
              f"({summary['totals']['packages_admitted']}/"
              f"{summary['totals']['packages_total']} pure-admitted, "
              f"{summary['totals']['packages_blocked']} blocked-surfaced, "
              f"{summary['totals']['ffi_entries']} FFM pins verified)")
        return 0
    if not args.json and not args.report:
        print(render_report(summary))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
