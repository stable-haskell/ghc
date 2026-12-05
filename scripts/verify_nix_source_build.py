#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Verify hermetic from-source Nix build manifests.

Validates a JSON manifest against the contract mirrored in
``scripts/release_source_build.nix`` (Note [Pinned hermetic source-build
contract]) and, when a Nix toolchain is present, checks the Nix expression
parses (``nix-instantiate --parse`` preferred, ``nix eval`` fallback) plus
scans it for banned impure wirings.

Fail-closed refusals (non-zero exit, error list on stdout/stderr):

- unpinned GHC source (``ghcSrc.rev`` must be 40 hex chars, ``ghcSrc.sha256``
  must be 64 lowercase hex chars or ``sha256-...`` SRI),
- missing platform tuples (all four of ``aarch64-darwin``,
  ``x86_64-darwin``, ``aarch64-linux``, ``x86_64-linux`` required),
- banned cardano-node crypto wiring (``crypto.source`` must be
  ``iohk-nix`` with overlay ``iohkNix.overlays.crypto``; stock nixpkgs
  libsodium wiring refused),
- impure network flags (``hermetic.allowNetwork`` must be ``false``,
  ``hermetic.offlineBuild`` must be ``true``),
- nondeterministic output layout (``outputs.layout`` must cover
  ``bin``/``lib``/``share``),
- Nix source bans: ``builtins.fetchTarball`` without a sha256 pin,
  stock-nixpkgs-libsodium wiring, ``allowNetwork = true``, ``__impure``.

Usage::

    python3 scripts/verify_nix_source_build.py --manifest manifest.json
    python3 scripts/verify_nix_source_build.py --manifest manifest.json \\
        --nix scripts/release_source_build.nix
"""
from __future__ import annotations

import argparse
import json
import re
import shutil
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

REQUIRED_SYSTEMS = (
    "aarch64-darwin",
    "x86_64-darwin",
    "aarch64-linux",
    "x86_64-linux",
)

MANIFEST_FORMAT = "nix-source-build-v1"

REV_RE = re.compile(r"^[0-9a-f]{40}$")
SHA256_RE = re.compile(r"^[0-9a-f]{64}$")
SRI_RE = re.compile(r"^sha256-[A-Za-z0-9+/]{43}=$")

BANNED_CRYPTO_SOURCE = "stock-nixpkgs-libsodium"
REQUIRED_CRYPTO_SOURCE = "iohk-nix"
REQUIRED_CRYPTO_OVERLAY = "iohkNix.overlays.crypto"

REQUIRED_LAYOUT = ("bin", "lib", "share")

#: Banned literals scanned in Nix sources (hermetic flag discipline).
BANNED_NIX_FETCHER = "builtins.fetchTarball"
IMPURE_FLAG_RE = re.compile(r"allowNetwork\s*=\s*true")


def _pinned_sha256(value: object) -> bool:
    return (
        isinstance(value, str)
        and (SHA256_RE.match(value) is not None or SRI_RE.match(value) is not None)
    )


def verify_manifest(doc: object) -> list[str]:
    """Return a list of refusal reasons; empty means the manifest is valid."""
    errors: list[str] = []
    if not isinstance(doc, dict):
        return ["manifest root must be a JSON object"]
    if doc.get("format") != MANIFEST_FORMAT:
        errors.append(
            "unsupported format %r (want %r)" % (doc.get("format"), MANIFEST_FORMAT)
        )
    ghc_src = doc.get("ghcSrc")
    if not isinstance(ghc_src, dict):
        errors.append("ghcSrc must be an object with rev + sha256")
    else:
        rev = ghc_src.get("rev")
        if not isinstance(rev, str) or REV_RE.match(rev) is None:
            errors.append("unpinned ghcSrc.rev (want 40 lowercase hex chars)")
        sha256 = ghc_src.get("sha256")
        if not _pinned_sha256(sha256):
            errors.append(
                "unpinned ghcSrc.sha256 (want 64 lowercase hex or sha256-... SRI)"
            )
    systems = doc.get("systems")
    if not isinstance(systems, list):
        errors.append("systems must be a list of platform tuples")
    else:
        for system in REQUIRED_SYSTEMS:
            if system not in systems:
                errors.append("missing platform tuple %r" % system)
        for system in systems:
            if system not in REQUIRED_SYSTEMS:
                errors.append("unexpected platform tuple %r" % system)
    crypto = doc.get("crypto")
    if not isinstance(crypto, dict):
        errors.append("crypto must be an object with source + overlay")
    else:
        source = crypto.get("source")
        overlay = crypto.get("overlay")
        if source != REQUIRED_CRYPTO_SOURCE:
            errors.append(
                "banned crypto wiring %r (want %r via %s)"
                % (source, REQUIRED_CRYPTO_SOURCE, REQUIRED_CRYPTO_OVERLAY)
            )
        if overlay != REQUIRED_CRYPTO_OVERLAY:
            errors.append(
                "bad crypto overlay %r (want %r)"
                % (overlay, REQUIRED_CRYPTO_OVERLAY)
            )
        if isinstance(source, str) and BANNED_CRYPTO_SOURCE in source:
            errors.append(
                "banned stock nixpkgs libsodium wiring for cardano-node crypto"
            )
        if isinstance(overlay, str) and BANNED_CRYPTO_SOURCE in overlay:
            errors.append(
                "banned stock nixpkgs libsodium wiring for cardano-node crypto"
            )
    hermetic = doc.get("hermetic")
    if not isinstance(hermetic, dict):
        errors.append("hermetic must be an object with allowNetwork + offlineBuild")
    else:
        if hermetic.get("allowNetwork") is not False:
            errors.append("impure network flag: hermetic.allowNetwork must be false")
        if hermetic.get("offlineBuild") is not True:
            errors.append("hermetic.offlineBuild must be true")
    outputs = doc.get("outputs")
    if not isinstance(outputs, dict):
        errors.append("outputs must be an object with deterministic layout")
    else:
        layout = outputs.get("layout")
        if not isinstance(layout, list) or not all(
            isinstance(e, str) for e in layout
        ):
            errors.append("outputs.layout must be a list of directory names")
        else:
            for entry in REQUIRED_LAYOUT:
                if entry not in layout:
                    errors.append(
                        "nondeterministic output layout: missing %r" % entry
                    )
    return errors


def check_nix_syntax(nix_path: Path) -> tuple[bool, str]:
    """Parse-check a Nix expression; (True, msg) when clean.

    Prefers ``nix-instantiate --parse`` and falls back to
    ``nix eval --raw``. When no Nix toolchain is on PATH, returns a
    skipped-clean verdict so offline machines fail open on syntax only —
    manifest validation above still fails closed independently.
    """
    text = nix_path.read_text(encoding="utf-8")
    if not text.strip():
        return False, "%s: empty nix expression" % nix_path
    parser = shutil.which("nix-instantiate")
    if parser is not None:
        proc = subprocess.run(
            [parser, "--parse", str(nix_path)],
            capture_output=True, text=True, timeout=120,
        )
        if proc.returncode == 0:
            return True, "nix-instantiate --parse clean"
        return False, "nix-instantiate --parse failed: %s" % (proc.stderr.strip()[-1000:])
    evaluator = shutil.which("nix")
    if evaluator is not None:
        proc = subprocess.run(
            [evaluator, "eval", "--raw", "--expr",
             "builtins.toString (builtins.tryEval (import %s)).success" % str(nix_path)],
            capture_output=True, text=True, timeout=120,
        )
        if proc.returncode == 0 and proc.stdout.strip() == "True":
            return True, "nix eval clean"
        return False, "nix eval failed: %s" % ((proc.stderr or proc.stdout).strip()[-1000:])
    return True, "nix toolchain absent: syntax check skipped (manifest still enforced)"


def check_nix_hermeticity(nix_path: Path) -> list[str]:
    """Scan a Nix source for banned impure wirings; empty means clean."""
    try:
        text = nix_path.read_text(encoding="utf-8")
    except OSError as exc:
        return ["cannot read nix module %s: %s" % (nix_path, exc)]
    errors: list[str] = []
    if BANNED_NIX_FETCHER in text:
        errors.append(
            "banned mutable fetcher %r without sha256 pin" % BANNED_NIX_FETCHER
        )
    if BANNED_CRYPTO_SOURCE in text:
        errors.append(
            "banned stock nixpkgs libsodium wiring for cardano-node crypto"
        )
    if IMPURE_FLAG_RE.search(text) is not None:
        errors.append("impure network flag: allowNetwork = true")
    if "__impure" in text:
        errors.append("banned __impure wiring")
    return errors


def verify_files(manifest_path: Path, nix_path: Path | None) -> list[str]:
    try:
        doc = json.loads(manifest_path.read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        return ["cannot read manifest %s: %s" % (manifest_path, exc)]
    errors = verify_manifest(doc)
    if nix_path is not None:
        if not nix_path.is_file():
            errors.append("nix module missing: %s" % nix_path)
        else:
            ok, msg = check_nix_syntax(nix_path)
            if not ok:
                errors.append(msg)
            errors.extend(check_nix_hermeticity(nix_path))
    return errors


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--manifest", required=True, help="manifest JSON to verify")
    parser.add_argument("--nix", default=None, help="Nix module to syntax-check")
    args = parser.parse_args(argv)
    errors = verify_files(
        Path(args.manifest), Path(args.nix) if args.nix else None
    )
    if errors:
        for err in errors:
            print("refused: %s" % err, file=sys.stderr)
        return 1
    print("source-build manifest OK")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
