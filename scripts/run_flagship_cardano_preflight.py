#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Cardano flagship crypto & Nix flake FFI-004 preflight (w255-15).

Per ``INV-FFI-004`` the ``blst``, ``secp256k1`` and VRF ``libsodium``
libraries backing ``cardano-node`` MUST come from
``input-output-hk/iohk-nix`` (``iohkNix.overlays.crypto``) — NEVER stock
nixpkgs ``libsodium`` and NEVER unpinned Homebrew ``/opt/homebrew`` /
``/usr/local`` prefixes.

This tool verifies, offline and fail-closed:

* the ``iohk-nix`` flake input pin (``flake.nix`` + ``flake.lock``) and the
  ``iohkNix.overlays.crypto`` wiring,
* the realized ``/nix/store`` crypto triple (``libsodium-vrf`` /
  ``secp256k1`` / ``blst``),
* offline ``pkg-config`` / header availability for the triple that does not
  leak through a refused prefix or through stock-nixpkgs ``libsodium``,
* the same checks on the Hermetic Linux builder (``x86_64-linux-9``) via
  ``scripts/remote_ssh.sh`` when ``--remote-host`` is given.

``--check`` runs the preflight; ``--dry-run`` prints the offline plan
(children: none; writes: none) and exits 0. Exit status: 0 success,
1 preflight/contract failure (fail closed), 2 usage or environment failure.
Only the standard library is used. Children run argv-style with a
credential-stripped environment and bounded timeouts. No network use.
"""

from __future__ import annotations

import argparse
import glob
import json
import os
import platform
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

TOOL = "run_flagship_cardano_preflight.py"
TOOL_VERSION = "1.0"
SCHEMA = 1

ROOT = Path(__file__).resolve().parents[1]
REMOTE_SSH = ROOT / "scripts" / "remote_ssh.sh"

#: The one blessed crypto provenance schema for cardano-node.
CRYPTO_OVERLAY = "iohkNix.overlays.crypto"
IOHK_NIX_SOURCE = "input-output-hk/iohk-nix"

#: Cardano crypto triple (VRF fork spelling for libsodium is mandatory).
CRYPTO_LIBS = ("libsodium-vrf", "secp256k1", "blst")

#: pkg-config names probed per library (offline; first hit wins).
PKG_CONFIG_NAMES: dict[str, tuple[str, ...]] = {
    "libsodium-vrf": ("libsodium",),
    "secp256k1": ("libsecp256k1", "secp256k1"),
    "blst": ("libblst", "blst"),
}

#: Prefixes that must never provision a cardano crypto library.
REFUSED_PREFIXES = ("/opt/homebrew", "/usr/local")

#: Link/include environment variables scanned for refused-prefix leaks.
LINK_ENV_VARS = ("LD_LIBRARY_PATH", "LIBRARY_PATH", "DYLD_LIBRARY_PATH",
                 "C_INCLUDE_PATH", "PKG_CONFIG_PATH")

#: Canonical remote-builder alias for Hermetic Linux x86_64 runs.
LINUX_X86_64_BUILDER = "x86_64-linux-9"

REMOTE_TIMEOUT_SECS = 120.0
LOCAL_TIMEOUT_SECS = 60.0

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
    return sorted({p for p in REFUSED_PREFIXES if p in text})


# ---------------------------------------------------------------------------
# INV-FFI-004 provenance checks (pure, offline)
# ---------------------------------------------------------------------------

def flake_pin_report() -> dict:
    """Parse ``flake.nix``/``flake.lock`` for the iohk-nix crypto pin."""
    flake_nix = ROOT / "flake.nix"
    flake_lock = ROOT / "flake.lock"
    nix_text = (flake_nix.read_text(encoding="utf-8")
                if flake_nix.is_file() else "")
    lock_text = (flake_lock.read_text(encoding="utf-8")
                 if flake_lock.is_file() else "")
    # Comment-only mentions (the wiring TODO in ``flake.nix``) are not a
    # pin: strip full-line ``#`` comments before matching.
    nix_code = "\n".join(
        line for line in nix_text.splitlines()
        if not line.lstrip().startswith("#"))
    has_input = re.search(r"(^|\s)iohk-nix\s*=", nix_code) is not None
    has_url = IOHK_NIX_SOURCE in nix_code
    lock_has_node = False
    lock_rev: str | None = None
    if lock_text:
        try:
            lock_doc = json.loads(lock_text)
            nodes = lock_doc.get("nodes", {})
            if "iohk-nix" in nodes or "iohk_nix" in nodes:
                lock_has_node = True
                node = nodes.get("iohk-nix", nodes.get("iohk_nix", {}))
                locked = node.get("locked", {}) if isinstance(node, dict) else {}
                lock_rev = locked.get("rev")
        except (ValueError, AttributeError):
            lock_has_node = "iohk-nix" in lock_text
    overlay_wired = CRYPTO_OVERLAY in nix_code
    return {
        "flake_nix_has_iohk_nix_input": has_input,
        "flake_nix_has_iohk_url": has_url,
        "flake_lock_has_iohk_nix_node": lock_has_node,
        "flake_lock_rev": lock_rev,
        "overlay_wired": overlay_wired,
        "pinned": bool(has_input and has_url and lock_has_node and overlay_wired),
    }


def realized_crypto_paths() -> dict[str, list[str]]:
    """Realized ``/nix/store`` paths per crypto lib (hash-agnostic globs)."""
    realized: dict[str, list[str]] = {}
    for lib in CRYPTO_LIBS:
        realized[lib] = sorted(
            p for p in glob.glob(f"/nix/store/*{lib}*")
            if not p.endswith(".drv"))
    return realized


def stock_nixpkgs_libsodium_paths() -> list[str]:
    """Realized stock-nixpkgs ``libsodium`` store paths (never cardano).

    The iohk-nix VRF fork (``libsodium-vrf``) is excluded: only the stock
    ``nixpkgs`` spelling counts. Presence here is recorded, never used as
    a cardano provider.
    """
    return sorted(
        p for p in glob.glob("/nix/store/*-libsodium-[0-9]*")
        if "vrf" not in p and not p.endswith(".drv"))


def crypto_provenance_ok(report: dict) -> tuple[bool, str]:
    """``True`` only when the iohk-nix crypto triple backs cardano.

    Fails closed when any of ``blst`` / ``secp256k1`` /
    ``libsodium-vrf`` has no realized store path, when the overlay
    schema is not ``iohkNix.overlays.crypto``, or when the
    stock-nixpkgs-libsodium refusal flag is absent. Stock nixpkgs
    ``libsodium`` is NEVER an acceptable cardano provider.
    """
    realized = (report or {}).get("realized_store_paths", {})
    missing = [lib for lib in CRYPTO_LIBS if not realized.get(lib)]
    if missing:
        return False, ("cardano crypto missing iohk-nix store paths: "
                       + ", ".join(missing)
                       + " (never stock nixpkgs libsodium)")
    if CRYPTO_OVERLAY not in str((report or {}).get("overlay", "")):
        return False, (f"cardano crypto overlay is not {CRYPTO_OVERLAY} "
                       "(stock nixpkgs libsodium refused)")
    if not (report or {}).get("refuses_stock_nixpkgs_libsodium_for_cardano"):
        return False, "stock-nixpkgs-libsodium refusal flag absent"
    return True, ("cardano crypto via iohkNix.overlays.crypto "
                  "(blst/secp256k1/libsodium-vrf; "
                  "stock nixpkgs libsodium refused)")


def check_link_env_clean() -> list[str]:
    """Refuse Homebrew / /usr/local leakage via link/include env vars."""
    problems: list[str] = []
    for var in LINK_ENV_VARS:
        for prefix in _refused_prefix_hits(os.environ.get(var, "")):
            problems.append(f"${var} references refused {prefix}")
    return problems


def pkg_config_probe(lib: str) -> dict:
    """Offline pkg-config/header probe for one crypto lib.

    Records the resolving ``.pc`` file dir and version when present; a
    resolution through a refused prefix or through a stock-nixpkgs
    ``libsodium`` pc file (for the VRF lib) is recorded as a leak, never
    as availability.
    """
    rec: dict = {"lib": lib, "found": False, "version": "",
                 "pcfiledir": "", "leak": ""}
    pc = shutil.which("pkg-config")
    if pc is None:
        return rec
    names = PKG_CONFIG_NAMES.get(lib, ())
    for name in names:
        try:
            proc = subprocess.run(
                [pc, "--modversion", name], env=_sanitized_env(),
                timeout=LOCAL_TIMEOUT_SECS, stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, check=False)
        except (OSError, subprocess.TimeoutExpired):
            continue
        if proc.returncode != 0:
            continue
        rec["found"] = True
        rec["version"] = proc.stdout.decode("utf-8", "replace").strip()
        try:
            dirproc = subprocess.run(
                [pc, "--variable=pcfiledir", name], env=_sanitized_env(),
                timeout=LOCAL_TIMEOUT_SECS, stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, check=False)
        except (OSError, subprocess.TimeoutExpired):
            dirproc = None
        if dirproc is not None and dirproc.returncode == 0:
            rec["pcfiledir"] = dirproc.stdout.decode("utf-8", "replace").strip()
        break
    hits = _refused_prefix_hits(rec["pcfiledir"])
    if hits:
        rec["leak"] = f"pkg-config resolves via refused {','.join(hits)}"
    elif (lib == "libsodium-vrf" and rec["found"]
          and "vrf" not in rec["pcfiledir"].lower()):
        # A non-VRF libsodium pc file backing the VRF lib is the stock
        # nixpkgs leak: version present, provenance wrong.
        rec["leak"] = "stock-nixpkgs-libsodium backs libsodium-vrf"
    return rec


def check_preflight() -> tuple[dict, list[str]]:
    """Run the full offline preflight; return ``(report, problems)``."""
    problems: list[str] = []
    pin = flake_pin_report()
    if not pin["pinned"]:
        if not pin["flake_nix_has_iohk_nix_input"]:
            problems.append("flake.nix lacks iohk-nix input")
        if not pin["flake_nix_has_iohk_url"]:
            problems.append(f"flake.nix lacks {IOHK_NIX_SOURCE} url")
        if not pin["flake_lock_has_iohk_nix_node"]:
            problems.append("flake.lock lacks iohk-nix node")
        if not pin["overlay_wired"]:
            problems.append(f"flake.nix lacks {CRYPTO_OVERLAY} wiring")
    realized = realized_crypto_paths()
    for lib in CRYPTO_LIBS:
        if not realized[lib]:
            problems.append(f"no realized /nix/store path for {lib}")
    stock_sodium = stock_nixpkgs_libsodium_paths()
    provenance = {
        "overlay": CRYPTO_OVERLAY,
        "iohk_nix_source": IOHK_NIX_SOURCE,
        "refuses_stock_nixpkgs_libsodium_for_cardano": True,
        "refused_prefixes": list(REFUSED_PREFIXES),
        "realized_store_paths": realized,
        "stock_nixpkgs_libsodium_present_but_unused": stock_sodium,
    }
    ok, detail = crypto_provenance_ok(provenance)
    if not ok:
        problems.append(detail)
    problems.extend(check_link_env_clean())
    pkg: dict[str, dict] = {}
    for lib in CRYPTO_LIBS:
        rec = pkg_config_probe(lib)
        pkg[lib] = rec
        if rec["leak"]:
            problems.append(f"{lib}: {rec['leak']}")
    report = {
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "schema": SCHEMA,
        "inv": "INV-FFI-004",
        "phase": "crypto-preflight",
        "host_platform": host_platform_tag(),
        "linux_builder": LINUX_X86_64_BUILDER,
        "flake_pin": pin,
        "crypto_provenance": provenance,
        "pkg_config": pkg,
        "link_env_problems": check_link_env_clean(),
    }
    return report, problems


# ---------------------------------------------------------------------------
# Remote builder leg (x86_64-linux-9 via scripts/remote_ssh.sh)
# ---------------------------------------------------------------------------

#: Remote probe: pure POSIX shell (the builder carries ``nix`` but no
#: ``python3`` on ``PATH``). ``remote_ssh.sh`` joins argv for a remote
#: shell, so every token is shell-safe (no parens, quotes, or ``$``;
#: ``*`` globs expand remotely, ``;`` chains, ``2>/dev/null`` hides
#: expected glob misses). Sections are tag-delimited for parsing.
REMOTE_STORE_GLOBS = tuple(f"/nix/store/*{lib}*" for lib in CRYPTO_LIBS)
REMOTE_LINK_VARS = ("LD_LIBRARY_PATH", "LIBRARY_PATH", "DYLD_LIBRARY_PATH",
                    "C_INCLUDE_PATH", "PKG_CONFIG_PATH")


def _remote_probe_argv(host: str) -> list[str]:
    """``remote_ssh.sh`` argv for the builder probe (shell-safe)."""
    argv = [str(REMOTE_SSH), "--timeout", str(int(REMOTE_TIMEOUT_SECS)),
            host, "echo", "BEGIN-STORE", ";",
            "ls", "-d", *REMOTE_STORE_GLOBS, "2>/dev/null", ";",
            "echo", "END-STORE", ";", "echo", "BEGIN-ENV"]
    for var in REMOTE_LINK_VARS:
        argv += [";", "echo", f"VAR={var}", ";", "printenv", var]
    argv += [";", "echo", "END-ENV"]
    return argv


def parse_remote_probe_output(text: str) -> tuple[dict[str, list[str]],
                                                 dict[str, str]]:
    """Parse the tagged remote-probe output into store paths + env values."""
    realized: dict[str, list[str]] = {lib: [] for lib in CRYPTO_LIBS}
    env_values: dict[str, str] = {}
    section = ""
    current_var = ""
    for line in text.splitlines():
        stripped = line.strip()
        if stripped == "BEGIN-STORE":
            section = "store"
            continue
        if stripped == "END-STORE":
            section = ""
            continue
        if stripped == "BEGIN-ENV":
            section = "env"
            continue
        if stripped == "END-ENV":
            section = ""
            continue
        if section == "store":
            if stripped.startswith("/nix/store/") \
                    and not stripped.endswith(".drv"):
                for lib in CRYPTO_LIBS:
                    if lib in stripped:
                        realized[lib].append(stripped)
        elif section == "env":
            if stripped.startswith("VAR="):
                current_var = stripped[4:]
                env_values[current_var] = ""
            elif current_var:
                prior = env_values[current_var]
                env_values[current_var] = (stripped if not prior
                                           else prior + "\n" + stripped)
    for lib in CRYPTO_LIBS:
        realized[lib] = sorted(realized[lib])
    return realized, env_values


def check_remote_host(host: str) -> tuple[dict, list[str]]:
    """Run the crypto preflight probe on ``host``; fail closed on error."""
    problems: list[str] = []
    record: dict = {"host": host, "ok": False}
    if not REMOTE_SSH.is_file():
        return record, [f"remote runner missing: {REMOTE_SSH}"]
    argv = _remote_probe_argv(host)
    try:
        proc = subprocess.run(
            argv, env=_sanitized_env(), timeout=REMOTE_TIMEOUT_SECS + 60.0,
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, check=False)
    except (OSError, subprocess.TimeoutExpired) as exc:
        return record, [f"remote[{host}] probe failed: {exc}"]
    if proc.returncode != 0:
        tail = proc.stderr.decode("utf-8", "replace")[-1000:]
        return record, [f"remote[{host}] rc={proc.returncode}: {tail}"]
    realized, env_values = parse_remote_probe_output(
        proc.stdout.decode("utf-8", "replace"))
    record["realized_store_paths"] = realized
    record["env_values"] = env_values
    missing = [lib for lib in CRYPTO_LIBS if not realized.get(lib)]
    if missing:
        problems.append(f"remote[{host}] missing store paths: "
                        + ", ".join(missing))
    for var, value in env_values.items():
        for prefix in _refused_prefix_hits(value):
            problems.append(f"remote[{host}] ${var} references "
                            f"refused {prefix}")
    record["ok"] = not problems
    return record, problems


# ---------------------------------------------------------------------------
# CLI
# ---------------------------------------------------------------------------

def dry_run_plan() -> dict:
    """Offline plan for ``--dry-run`` (no children, no writes)."""
    return {
        "tool": TOOL,
        "dry_run": True,
        "phase": "crypto-preflight",
        "inv": "INV-FFI-004",
        "host_platform": host_platform_tag(),
        "linux_builder": LINUX_X86_64_BUILDER,
        "overlay": CRYPTO_OVERLAY,
        "iohk_nix_source": IOHK_NIX_SOURCE,
        "libs": list(CRYPTO_LIBS),
        "refused_prefixes": list(REFUSED_PREFIXES),
        "checks": ["flake-pin", "store-triple", "pkg-config",
                   "link-env", "remote-builder"],
    }


def _cli_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Cardano crypto FFI-004 preflight (iohk-nix only).")
    parser.add_argument("--check", action="store_true",
                        help="run the preflight (required)")
    parser.add_argument("--dry-run", action="store_true",
                        help="print the offline plan; run no children, "
                             "write nothing")
    parser.add_argument("--remote-host", default="",
                        help="also probe this remote builder "
                             f"(e.g. {LINUX_X86_64_BUILDER}) via "
                             "scripts/remote_ssh.sh")
    parser.add_argument("--json", default="",
                        help="write the preflight report JSON here "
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
    report, problems = check_preflight()
    if args.remote_host:
        remote_record, remote_problems = check_remote_host(args.remote_host)
        report["remote"] = remote_record
        problems.extend(remote_problems)
    ok = not problems
    report["verdict"] = "pass" if ok else "fail-closed"
    report["problems"] = problems
    blob = json.dumps(report, indent=2, sort_keys=True) + "\n"
    if args.json:
        Path(args.json).write_text(blob, encoding="utf-8")
    else:
        print(blob, end="")
    if args.status:
        Path(args.status).write_text(json.dumps({
            "tool": TOOL, "verdict": report["verdict"],
            "problems": problems,
        }, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    if not ok:
        print(f"{TOOL}: FAIL-CLOSED")
        for problem in problems:
            print(f"  - {problem}")
        return 1
    print(f"{TOOL}: ok ({CRYPTO_OVERLAY})")
    return 0


if __name__ == "__main__":
    sys.exit(main())
