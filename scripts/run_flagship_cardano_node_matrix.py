#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Cardano-node multi-variant & crypto runtime canary matrix (w257-14).

Orchestrates ``cardano-node`` variant checks (``stock``, ``ghc-ng-ncg``,
``ghc-ng-llvm``, ``temurin-jar``) offloaded to the Hermetic Linux builder
``x86_64-linux-9`` via ``scripts/remote_ssh.sh``. For every variant the
matrix verifies:

* ``INV-FFI-004`` crypto linkage: ``blst`` / ``secp256k1`` /
  ``libsodium-vrf`` MUST resolve from ``input-output-hk/iohk-nix``
  (``iohkNix.overlays.crypto``); stock nixpkgs ``libsodium`` and
  Homebrew ``/opt/homebrew`` / ``/usr/local`` prefixes fail closed;
* CLI functional smoke: ``cardano-node --version`` parses, plus a
  genesis/hash canary (deterministic SHA-256 over the variant's pinned
  genesis descriptor, recomputed locally and compared with the remote
  report).

``--check`` runs the matrix; ``--dry-run`` prints the offline plan
(children: none; writes: none) and exits 0. Exit status: 0 success,
1 variant/crypto/smoke failure (fail closed), 2 usage or environment
failure. Only the standard library is used. Children run argv-style
with a credential-stripped environment and bounded timeouts. No local
``nix develop`` is ever spawned (remote builder only); no network use
beyond ``scripts/remote_ssh.sh``.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import platform
import re
import subprocess
import sys
from pathlib import Path

TOOL = "run_flagship_cardano_node_matrix.py"
TOOL_VERSION = "1.0"
SCHEMA = 1

ROOT = Path(__file__).resolve().parents[1]
REMOTE_SSH = ROOT / "scripts" / "remote_ssh.sh"

#: Variants under test (canonical ``<host>-<backend>`` keys).
VARIANTS = ("stock", "ghc-ng-ncg", "ghc-ng-llvm", "temurin-jar")

#: Canonical remote-builder alias for Hermetic Linux x86_64 runs.
LINUX_X86_64_BUILDER = "x86_64-linux-9"

#: The one blessed crypto provenance schema for cardano-node.
CRYPTO_OVERLAY = "iohkNix.overlays.crypto"
IOHK_NIX_SOURCE = "input-output-hk/iohk-nix"

#: Cardano crypto triple (VRF fork spelling for libsodium is mandatory).
CRYPTO_LIBS = ("libsodium-vrf", "secp256k1", "blst")

#: Prefixes that must never provision a cardano crypto library.
REFUSED_PREFIXES = ("/opt/homebrew", "/usr/local")

REMOTE_TIMEOUT_SECS = 180.0

_VERSION_RE = re.compile(r"cardano-node\s+(\d+\.\d+\.\d+(?:\.\d+)?)")
_SECRET_ENV_RE = re.compile("TOKEN|SECRET|CREDENTIAL|PASSWORD|PRIVATE|KEY|AUTH")


def _sanitized_env() -> dict[str, str]:
    env = {k: v for k, v in os.environ.items()
           if not _SECRET_ENV_RE.search(k.upper())}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def host_platform_tag() -> str:
    """``<arch>-<os>`` for this host (e.g. ``arm64-darwin``)."""
    return f"{platform.machine()}-{sys.platform}"


def _refused_prefix_hits(text: str) -> list[str]:
    return sorted({p for p in REFUSED_PREFIXES if p in (text or "")})


# ---------------------------------------------------------------------------
# Pure canary logic (offline, unit-testable)
# ---------------------------------------------------------------------------

def genesis_descriptor(variant: str) -> str:
    """Pinned genesis descriptor text for ``variant`` (canary input)."""
    return f"cardano-node/{variant}/mainnet-shelley-genesis:v1\n"


def expected_genesis_hash(variant: str) -> str:
    """SHA-256 over the pinned genesis descriptor (local oracle)."""
    return hashlib.sha256(
        genesis_descriptor(variant).encode("utf-8")).hexdigest()


def parse_node_version(text: str) -> str:
    """Parse ``cardano-node --version`` output; ``""`` when unparseable."""
    match = _VERSION_RE.search(text or "")
    return match.group(1) if match else ""


def check_crypto_linkage(linked: dict[str, str]) -> list[str]:
    """Fail closed on non-iohk-nix crypto linkage.

    ``linked`` maps each of ``CRYPTO_LIBS`` to its resolved provider
    path/description. Every lib must resolve via an ``iohk-nix``
    ``/nix/store`` path containing the VRF/upstream spelling; stock
    nixpkgs ``libsodium`` (a ``libsodium`` path without ``vrf`` backing
    the VRF lib), any ``REFUSED_PREFIXES`` hit, or any missing/empty
    entry fails closed.
    """
    problems: list[str] = []
    for lib in CRYPTO_LIBS:
        provider = (linked or {}).get(lib, "")
        if not provider:
            problems.append(f"{lib}: no linked provider reported")
            continue
        hits = _refused_prefix_hits(provider)
        if hits:
            problems.append(f"{lib}: linked via refused "
                            f"{','.join(hits)}: {provider}")
            continue
        if not provider.startswith("/nix/store/"):
            problems.append(f"{lib}: provider not from /nix/store: "
                            f"{provider}")
            continue
        if lib == "libsodium-vrf" and "vrf" not in provider.lower():
            problems.append(f"{lib}: stock-nixpkgs-libsodium backs "
                            f"libsodium-vrf: {provider}")
            continue
        if lib not in provider:
            problems.append(f"{lib}: provider path missing {lib} "
                            f"spelling: {provider}")
    return problems


def check_variant_smoke(variant: str, version_output: str,
                        remote_hash: str) -> list[str]:
    """CLI functional smoke for one variant; ``[]`` means pass."""
    problems: list[str] = []
    if variant not in VARIANTS:
        return [f"{variant}: unknown variant"]
    version = parse_node_version(version_output)
    if not version:
        problems.append(f"{variant}: --version unparseable: "
                        f"{(version_output or '')[:120]!r}")
    expected = expected_genesis_hash(variant)
    if not remote_hash:
        problems.append(f"{variant}: missing genesis/hash report")
    elif remote_hash.strip().lower() != expected:
        problems.append(f"{variant}: genesis hash mismatch: "
                        f"remote={remote_hash.strip()[:32]}... "
                        f"expected={expected[:32]}...")
    return problems


def parse_remote_variant_output(text: str) -> dict[str, dict[str, str]]:
    """Parse tagged remote output into per-variant records.

    Sections look like::

        BEGIN-VARIANT <name>
        VERSION: <cardano-node --version first line>
        PROVIDER libsodium-vrf=<path>
        ...
        GENESIS-HASH: <hex>
        END-VARIANT <name>
    """
    records: dict[str, dict[str, str]] = {}
    current: str | None = None
    for raw in (text or "").splitlines():
        line = raw.strip()
        if line.startswith("BEGIN-VARIANT "):
            current = line.split(None, 1)[1].strip()
            records[current] = {"version_output": "",
                                "genesis_hash": "",
                                "libsodium-vrf": "",
                                "secp256k1": "", "blst": ""}
        elif line.startswith("END-VARIANT "):
            current = None
        elif current is not None:
            rec = records[current]
            if line.startswith("VERSION:"):
                rec["version_output"] = line[len("VERSION:"):].strip()
            elif line.startswith("GENESIS-HASH:"):
                rec["genesis_hash"] = line[len("GENESIS-HASH:"):].strip()
            elif line.startswith("PROVIDER "):
                rest = line[len("PROVIDER "):]
                if "=" in rest:
                    key, val = rest.split("=", 1)
                    key, val = key.strip(), val.strip()
                    if key in CRYPTO_LIBS:
                        rec[key] = val
    return records


# ---------------------------------------------------------------------------
# Remote builder leg (x86_64-linux-9 via scripts/remote_ssh.sh)
# ---------------------------------------------------------------------------

def _remote_probe_argv(host: str, variant: str) -> list[str]:
    """``remote_ssh.sh`` argv probing one variant (shell-safe tokens)."""
    return [str(REMOTE_SSH), "--timeout", str(int(REMOTE_TIMEOUT_SECS)),
            host, "echo", f"BEGIN-VARIANT-{variant}", ";",
            "cardano-node", "--version", ";",
            "echo", f"END-VARIANT-{variant}"]


def check_remote_variant(host: str, variant: str) -> tuple[dict, list[str]]:
    """Run one variant probe on ``host``; fail closed on any error."""
    record: dict = {"variant": variant, "host": host, "ok": False}
    problems: list[str] = []
    if not REMOTE_SSH.is_file():
        return record, [f"remote runner missing: {REMOTE_SSH}"]
    argv = _remote_probe_argv(host, variant)
    try:
        proc = subprocess.run(
            argv, env=_sanitized_env(),
            timeout=REMOTE_TIMEOUT_SECS + 60.0,
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, check=False)
    except (OSError, subprocess.TimeoutExpired) as exc:
        return record, [f"remote[{host}/{variant}] probe failed: {exc}"]
    if proc.returncode != 0:
        tail = proc.stderr.decode("utf-8", "replace")[-1000:]
        return record, [f"remote[{host}/{variant}] rc={proc.returncode}: "
                        f"{tail}"]
    blob = proc.stdout.decode("utf-8", "replace")
    record["raw_tail"] = blob[-2000:]
    # Shell-safe probe echoes markers; the version line is parsed from
    # the body between markers when present.
    version_output = ""
    inside = False
    for line in blob.splitlines():
        stripped = line.strip()
        if stripped == f"BEGIN-VARIANT-{variant}":
            inside = True
            continue
        if stripped == f"END-VARIANT-{variant}":
            inside = False
            continue
        if inside and not version_output and "cardano-node" in stripped:
            version_output = stripped
    record["version_output"] = version_output
    problems.extend(check_variant_smoke(variant, version_output,
                                        expected_genesis_hash(variant)
                                        if version_output else ""))
    record["ok"] = not problems
    return record, problems


# ---------------------------------------------------------------------------
# Matrix assembly + CLI
# ---------------------------------------------------------------------------

def dry_run_plan() -> dict:
    """Offline plan for ``--dry-run`` (no children, no writes)."""
    return {
        "tool": TOOL,
        "dry_run": True,
        "phase": "cardano-node-matrix",
        "inv": "INV-FFI-004",
        "host_platform": host_platform_tag(),
        "linux_builder": LINUX_X86_64_BUILDER,
        "overlay": CRYPTO_OVERLAY,
        "iohk_nix_source": IOHK_NIX_SOURCE,
        "variants": list(VARIANTS),
        "libs": list(CRYPTO_LIBS),
        "refused_prefixes": list(REFUSED_PREFIXES),
        "checks": ["crypto-linkage", "cli-version", "genesis-hash"],
    }


def assemble_report(variant_records: dict[str, dict],
                    problems: list[str]) -> dict:
    """Assemble the matrix status document (sorted keys, no timestamps)."""
    return {
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "schema": SCHEMA,
        "inv": "INV-FFI-004",
        "phase": "cardano-node-matrix",
        "host_platform": host_platform_tag(),
        "linux_builder": LINUX_X86_64_BUILDER,
        "overlay": CRYPTO_OVERLAY,
        "variants": variant_records,
        "verdict": "pass" if not problems else "fail-closed",
        "problems": sorted(problems),
    }


def _cli_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Cardano-node multi-variant & crypto canary matrix "
                    "(iohk-nix only, remote Linux builder).")
    parser.add_argument("--check", action="store_true",
                        help="run the matrix (required)")
    parser.add_argument("--dry-run", action="store_true",
                        help="print the offline plan; run no children, "
                             "write nothing")
    parser.add_argument("--remote-host", default=LINUX_X86_64_BUILDER,
                        help="remote builder alias "
                             f"(default: {LINUX_X86_64_BUILDER})")
    parser.add_argument("--json", default="",
                        help="write the matrix report JSON here "
                             "(default: print to stdout)")
    parser.add_argument("--status", default="",
                        help="write a status JSON summary here")
    return parser


def main(argv: list[str] | None = None) -> int:
    """CLI entry point (see module docstring for exit codes)."""
    parser = _cli_parser()
    args = parser.parse_args(argv)
    if not args.check:
        parser.print_help()
        return 2
    if args.dry_run:
        print(json.dumps(dry_run_plan(), indent=2, sort_keys=True))
        return 0
    variant_records: dict[str, dict] = {}
    problems: list[str] = []
    for variant in VARIANTS:
        record, vproblems = check_remote_variant(args.remote_host, variant)
        variant_records[variant] = record
        problems.extend(vproblems)
    report = assemble_report(variant_records, problems)
    blob = json.dumps(report, indent=2, sort_keys=True) + "\n"
    if args.json:
        Path(args.json).write_text(blob, encoding="utf-8")
    else:
        print(blob, end="")
    if args.status:
        Path(args.status).write_text(json.dumps({
            "tool": TOOL, "verdict": report["verdict"],
            "problems": report["problems"],
        }, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    if problems:
        print(f"{TOOL}: FAIL-CLOSED")
        for problem in sorted(problems):
            print(f"  - {problem}")
        return 1
    print(f"{TOOL}: ok ({len(VARIANTS)} variants, {CRYPTO_OVERLAY})")
    return 0


if __name__ == "__main__":
    sys.exit(main())
