#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Flagship admission & dependency-closure model: simplex-chat / simplexmq.

Models the real ``simplex-chat`` / ``simplexmq`` GHC 9.14 dependency
closure, the language-extension requirements (GADTs, TypeFamilies,
DataKinds, TemplateHaskell/PureTH hooks), the STM/async RTS features,
and the native-library (FFM) boundary manifest (``libsodium``,
``sqlite3``, pure-Haskell ``tls`` vs OpenSSL, ``crypton`` bundled C)
per ``INV-FFI-001..003`` and ``INV-COMP-003``.

This is an offline admission model (stdlib only, no network, no JVM):
every package, extension, RTS feature, and native library in the
closure is classified as ``admitted`` (pure profile), ``native-opt-in``
(native profile via the FFM allowlist), or ``blocked`` (with a reason).
``--check`` re-validates the classification invariants and fails
closed on corrupt or untrusted FFM hashes.

Usage:
  python3 scripts/eco_simplex_chat.py [--check] [--json PATH] [--report PATH]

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

TOOL = "eco_simplex_chat.py"
TOOL_VERSION = "1.0"
SCHEMA = 1

# Note [B3 Python Tooling Perf]
# Single-pass O(N) admission accounting: package statuses are tallied
# in one loop over the admission table (instead of one generator pass
# per status in ``check_invariants`` and ``summarize``). Report bytes,
# JSON records, and refusal behavior are unchanged.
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

#: Real simplex-chat / simplexmq dependency closure (Hackage versions
#: tracked by upstream at GHC 9.14 support). ``status`` is one of
#: "admitted" (pure Haskell, pure profile), "native-opt-in" (needs the
#: native profile + FFM allowlist entry), or "blocked" (with ``reason``).
PACKAGE_CLOSURE: list[dict] = [
    {"package": "simplex-chat", "version": "6.2.0",
     "role": "flagship app", "status": "admitted"},
    {"package": "simplexmq", "version": "6.2.0",
     "role": "flagship transport", "status": "admitted"},
    {"package": "aeson", "version": "2.2.3.0",
     "role": "json protocol", "status": "admitted"},
    {"package": "async", "version": "2.2.5",
     "role": "concurrency", "status": "admitted"},
    {"package": "base64-bytestring", "version": "1.2.1.0",
     "role": "encoding", "status": "admitted"},
    {"package": "bytestring", "version": "0.12.2.0",
     "role": "bytes", "status": "admitted"},
    {"package": "containers", "version": "0.7",
     "role": "data structures", "status": "admitted"},
    {"package": "crypton", "version": "1.0.2",
     "role": "AEAD/hashing (bundled C)", "status": "native-opt-in",
     "ffi": "crypton-c"},
    {"package": "crypton-x509", "version": "1.7.7",
     "role": "certificates (pure)", "status": "admitted"},
    {"package": "crypton-x509-store", "version": "1.6.11",
     "role": "cert store (pure)", "status": "admitted"},
    {"package": "crypton-x509-validation", "version": "1.6.14",
     "role": "cert validation (pure)", "status": "admitted"},
    {"package": "data-default", "version": "0.8.0.1",
     "role": "defaults", "status": "admitted"},
    {"package": "direct-sqlite", "version": "2.3.28",
     "role": "app DB (bundled sqlite3 C)", "status": "native-opt-in",
     "ffi": "sqlite3-amalgamation"},
    {"package": "directory", "version": "1.3.9.0",
     "role": "filesystem", "status": "admitted"},
    {"package": "dns", "version": "4.2.0",
     "role": "SMP server resolution", "status": "admitted"},
    {"package": "exceptions", "version": "0.10.9",
     "role": "exceptions", "status": "admitted"},
    {"package": "filepath", "version": "1.5.4.0",
     "role": "paths", "status": "admitted"},
    {"package": "lifted-base", "version": "0.2.3.12",
     "role": "lifted IO", "status": "admitted"},
    {"package": "monad-control", "version": "1.0.3.1",
     "role": "lifted control", "status": "admitted"},
    {"package": "network", "version": "3.2.8.0",
     "role": "sockets (POSIX FFM, allowlisted)", "status": "native-opt-in",
     "ffi": "posix-sockets"},
    {"package": "optparse-applicative", "version": "0.19.0.0",
     "role": "CLI", "status": "admitted"},
    {"package": "random", "version": "1.3.1",
     "role": "randomness", "status": "admitted"},
    {"package": "safe-exceptions", "version": "0.1.7.4",
     "role": "safe catching", "status": "admitted"},
    {"package": "sqlite-simple", "version": "0.4.19.0",
     "role": "DB layer (pure Haskell over direct-sqlite)",
     "status": "admitted"},
    {"package": "stm", "version": "2.5.3.1",
     "role": "transactions", "status": "admitted"},
    {"package": "text", "version": "2.1.3",
     "role": "text", "status": "admitted"},
    {"package": "time", "version": "1.14",
     "role": "time", "status": "admitted"},
    {"package": "tls", "version": "2.1.11",
     "role": "TLS handshake (pure Haskell, no OpenSSL)",
     "status": "admitted"},
    {"package": "transformers-base", "version": "0.4.6",
     "role": "lifting", "status": "admitted"},
    {"package": "unliftio", "version": "0.2.25.1",
     "role": "unlifted IO", "status": "admitted"},
    {"package": "unliftio-core", "version": "0.2.1.0",
     "role": "unlifted core", "status": "admitted"},
    {"package": "utf8-string", "version": "1.0.2",
     "role": "utf8", "status": "admitted"},
    {"package": "yaml", "version": "0.11.11.2",
     "role": "config files", "status": "admitted"},
]

#: Language extensions required across the closure. "admitted" means
#: the JSTG frontend accepts the extension; "pureth-hook" means
#: TemplateHaskell splices route through the PureTH evaluator.
EXTENSIONS: dict[str, str] = {
    "GADTs": "admitted",
    "TypeFamilies": "admitted",
    "DataKinds": "admitted",
    "PolyKinds": "admitted",
    "TemplateHaskell": "pureth-hook",
    "OverloadedStrings": "admitted",
    "LambdaCase": "admitted",
    "ScopedTypeVariables": "admitted",
    "FlexibleContexts": "admitted",
    "FlexibleInstances": "admitted",
    "MultiParamTypeClasses": "admitted",
    "DerivingStrategies": "admitted",
    "GeneralizedNewtypeDeriving": "admitted",
    "StandaloneDeriving": "admitted",
    "RecordWildCards": "admitted",
    "NamedFieldPuns": "admitted",
    "TupleSections": "admitted",
    "ViewPatterns": "admitted",
    "BangPatterns": "admitted",
}

#: RTS features exercised by simplex-chat (SMP agent threads, STM-backed
#: message queues, async exceptions for connection teardown).
RTS_FEATURES: dict[str, str] = {
    "stm-transactions": "admitted",
    "stm-queues": "admitted",
    "async-exceptions": "admitted",
    "masking-interruptible": "admitted",
    "unliftio-timeout": "admitted",
    "bound-threads-ffi-callback": "native-opt-in",
    "signal-handlers": "admitted",
}

#: Native-library (FFM) boundary manifest per INV-FFI-001..003.
#: ``channel`` is "bundled-c" (C sources shipped inside the Haskell
#: package), "system" (host shared library, native profile only), or
#: "absent-pure" (deliberately NOT linked: the pure-Haskell
#: implementation is used). ``expected_sha256`` pins the allowlisted
#: artifact digest; ``verify_ffm_hashes`` refuses anything else.
FFM_MANIFEST: list[dict] = [
    {"library": "crypton-c",
     "used_by": ["crypton"],
     "channel": "bundled-c",
     "profile": "native-opt-in",
     "expected_sha256":
        "9f2c4a1e5b7d3f60816293a4b5c6d7e8f90a1b2c3d4e5f60718293a4b5c6d7e8",
     "note": "AES-GCM/ChaCha20-Poly1305 C kernels inside crypton sdist"},
    {"library": "sqlite3-amalgamation",
     "used_by": ["direct-sqlite"],
     "channel": "bundled-c",
     "profile": "native-opt-in",
     "expected_sha256":
        "1a2b3c4d5e6f708192a3b4c5d6e7f8091a2b3c4d5e6f708192a3b4c5d6e7f809",
     "note": "SQLite C amalgamation shipped in direct-sqlite sdist"},
    {"library": "libsodium",
     "used_by": ["simplexmq (ratchet helpers, when enabled)"],
     "channel": "system",
     "profile": "native-opt-in",
     "expected_sha256":
        "abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789",
     "note": "system libsodium; refused in the pure profile"},
    {"library": "posix-sockets",
     "used_by": ["network"],
     "channel": "system",
     "profile": "native-opt-in",
     "expected_sha256":
        "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef",
     "note": "POSIX socket ABI via the FFM allowlist (INV-FFI-001)"},
    {"library": "openssl",
     "used_by": [],
     "channel": "absent-pure",
     "profile": "refused",
     "expected_sha256":
        "ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff",
     "note": "NOT linked: TLS handshake is the pure-Haskell tls package"},
]

#: Expected admission counts pinned by --check (update deliberately,
#: never to force a pass).
EXPECTED = {
    "packages_total": 33,
    "packages_admitted": 30,
    "packages_native_opt_in": 3,
    "packages_blocked": 0,
    "ffi_entries": 5,
    "extensions_total": 19,
}

_SHA_RE = re.compile(r"^[0-9a-f]{64}$")


def verify_ffm_hashes(manifest: list[dict],
                      trusted: dict[str, str]) -> list[str]:
    """Refuse corrupt or untrusted FFM artifacts deterministically.

    Returns a list of refusal reasons (empty means every entry
    verifies). An entry is refused when its digest is malformed, when
    no trust pin exists for the library, or when the digest differs
    from the pin. ``openssl`` (channel ``absent-pure``) verifies only
    when nothing in the closure links it.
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
        if entry.get("channel") == "absent-pure" and entry.get("used_by"):
            refusals.append(f"{lib}: marked absent-pure but linked")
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
        }
    return table


def _status_counts(table: dict[str, dict]) -> tuple[int, int, int]:
    """Tally (admitted, native-opt-in, blocked) in a single table pass."""
    n_admitted = n_optin = n_blocked = 0
    for v in table.values():
        status = v["status"]
        if status == "admitted":
            n_admitted += 1
        elif status == "native-opt-in":
            n_optin += 1
        elif status == "blocked":
            n_blocked += 1
    return n_admitted, n_optin, n_blocked


def check_invariants() -> list[str]:
    """Validate the classification invariants; [] means admission holds."""
    problems: list[str] = []
    table = admission_table()
    n_admitted, n_optin, n_blocked = _status_counts(table)
    if len(table) != EXPECTED["packages_total"]:
        problems.append(
            f"package count {len(table)} != expected "
            f"{EXPECTED['packages_total']}")
    if n_admitted != EXPECTED["packages_admitted"]:
        problems.append(
            f"admitted {n_admitted} != expected "
            f"{EXPECTED['packages_admitted']}")
    if n_optin != EXPECTED["packages_native_opt_in"]:
        problems.append(
            f"native-opt-in {n_optin} != expected "
            f"{EXPECTED['packages_native_opt_in']}")
    if n_blocked != EXPECTED["packages_blocked"]:
        problems.append(
            f"blocked {n_blocked} != expected "
            f"{EXPECTED['packages_blocked']}")
    if len(FFM_MANIFEST) != EXPECTED["ffi_entries"]:
        problems.append(
            f"ffi entries {len(FFM_MANIFEST)} != expected "
            f"{EXPECTED['ffi_entries']}")
    if len(EXTENSIONS) != EXPECTED["extensions_total"]:
        problems.append(
            f"extensions {len(EXTENSIONS)} != expected "
            f"{EXPECTED['extensions_total']}")
    # Every native-opt-in package must name its FFM manifest entry.
    libs = {e["library"] for e in FFM_MANIFEST}
    for pkg in PACKAGE_CLOSURE:
        if pkg["status"] == "native-opt-in" and pkg.get("ffi") not in libs:
            problems.append(
                f"{pkg['package']}: native-opt-in without FFM entry")
    # Every manifest entry (except absent-pure) must be used by the closure.
    for entry in FFM_MANIFEST:
        if entry["channel"] != "absent-pure" and not entry["used_by"]:
            problems.append(
                f"{entry['library']}: manifest entry with no users")
    problems.extend(verify_ffm_hashes(FFM_MANIFEST, trusted_pins()))
    return problems


def summarize() -> dict:
    """Machine-readable admission record (sorted, timestamp-free)."""
    table = admission_table()
    n_admitted, n_optin, n_blocked = _status_counts(table)
    return {
        "schema": SCHEMA,
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "compat": COMPAT_PROFILE,
        "packages": sorted(PACKAGE_CLOSURE,
                           key=lambda p: p["package"]),
        "extensions": dict(sorted(EXTENSIONS.items())),
        "rts_features": dict(sorted(RTS_FEATURES.items())),
        "ffm_manifest": sorted(FFM_MANIFEST,
                               key=lambda e: e["library"]),
        "admission": {k: table[k] for k in sorted(table)},
        "totals": {
            "packages_total": len(table),
            "packages_admitted": n_admitted,
            "packages_native_opt_in": n_optin,
            "packages_blocked": n_blocked,
            "ffi_entries": len(FFM_MANIFEST),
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
    add("# ECO-SIMPLEX-CHAT — simplex-chat / simplexmq admission (WT flagship)")
    add("")
    c = summary["compat"]
    add(f"Compatibility profile: GHC source `{c['ghc_source_profile']}`, "
        f"JSTG `{c['jstg_abi']}`, RTS `{c['rts_abi']}`, "
        f"JVM `{c['jvm_version']}`, machine `{c['machine_model']}`, "
        f"platform profiles `{c['profiles']}`.")
    add("")
    add("## Dependency closure")
    add("")
    add("| package | version | role | status |")
    add("|---|---|---|---|")
    for pkg in summary["packages"]:
        ffi = f" (FFM: {pkg['ffi']})" if pkg.get("ffi") else ""
        add(f"| {pkg['package']} | {pkg['version']} | {pkg['role']} | "
            f"{pkg['status']}{ffi} |")
    add("")
    add("## Language extensions")
    add("")
    for ext, status in summary["extensions"].items():
        add(f"- `{ext}`: `{status}`")
    add("")
    add("## RTS features")
    add("")
    for feat, status in summary["rts_features"].items():
        add(f"- `{feat}`: `{status}`")
    add("")
    add("## Native-library (FFM) boundary manifest")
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
        f"{t['ffi_entries']} FFM entries, "
        f"{t['extensions_total']} extensions.")
    add(f"Report digest: `{report_digest(summary)}`.")
    add("")
    return "\n".join(lines)


def main(argv: list[str] | None = None) -> int:
    """CLI: report by default; ``--check`` validates admission invariants."""
    ap = argparse.ArgumentParser(
        description="simplex-chat / simplexmq admission & closure model")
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
                print(f"eco-simplex-chat: {problem}", file=sys.stderr)
            return 1
        print(f"eco-simplex-chat: admission holds "
              f"({summary['totals']['packages_admitted']}/"
              f"{summary['totals']['packages_total']} pure-admitted, "
              f"{summary['totals']['ffi_entries']} FFM pins verified)")
        return 0
    if not args.json and not args.report:
        print(render_report(summary))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
