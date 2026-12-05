#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Verify hermetic static-prebuild Nix release manifests.

Validates a JSON manifest against the contract mirrored in
``scripts/release_prebuilds.nix`` (Note [Pinned static-prebuild contract])
and, when a Nix toolchain is present, checks the Nix expression parses
(``nix-instantiate --parse`` preferred, ``nix eval`` fallback).

Fail-closed refusals (non-zero exit, error list on stdout/stderr):

- missing platform tuples (all four of ``aarch64-darwin``,
  ``x86_64-darwin``, ``aarch64-linux``, ``x86_64-linux`` required),
- malformed SHA-256 (must be 64 lowercase hex chars),
- mutable URLs (``latest`` / branch refs / unpinned selectors),
- empty closure metadata (``closureBytes`` must be a positive int,
  ``smoke.command``/``smoke.expect`` must be non-empty),
- empty substituter / trust-key configuration.

Usage::

    python3 scripts/verify_nix_static_prebuilds.py --manifest manifest.json
    python3 scripts/verify_nix_static_prebuilds.py --manifest manifest.json \\
        --nix scripts/release_prebuilds.nix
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

MANIFEST_FORMAT = "nix-static-prebuilds-v1"

SHA256_RE = re.compile(r"^[0-9a-f]{64}$")

#: URL substrings that mark a mutable / unpinned reference. Matched
#: case-insensitively against the full URL.
MUTABLE_URL_MARKERS = (
    "latest",
    "/main",
    "/master",
    "/head",
    "/unstable",
    "/trunk",
    "branch=",
    "channel=",
)

#: A pinned URL embeds either a `/vX.Y.../` (or `-vX.Y`) version tag or a
#: 40-char hex commit revision. Anything else is treated as unpinned.
PINNED_RE = re.compile(r"(v\d+\.\d+|[0-9a-f]{40})")


def _mutable_url_reason(url: str) -> str | None:
    lowered = url.lower()
    for marker in MUTABLE_URL_MARKERS:
        if marker in lowered:
            return "mutable URL marker %r" % marker
    if not url.startswith("https://"):
        return "URL must use https://"
    if PINNED_RE.search(url) is None:
        return "URL carries no pinned version tag or commit revision"
    return None


def verify_manifest(doc: object) -> list[str]:
    """Return a list of refusal reasons; empty means the manifest is valid."""
    errors: list[str] = []
    if not isinstance(doc, dict):
        return ["manifest root must be a JSON object"]
    if doc.get("format") != MANIFEST_FORMAT:
        errors.append(
            "unsupported format %r (want %r)" % (doc.get("format"), MANIFEST_FORMAT)
        )
    substituters = doc.get("substituters")
    if not isinstance(substituters, list) or not substituters:
        errors.append("substituters must be a non-empty list")
    else:
        for sub in substituters:
            if not isinstance(sub, str) or not sub.startswith("https://"):
                errors.append("bad substituter entry %r" % (sub,))
    keys = doc.get("trustedPublicKeys")
    if not isinstance(keys, list) or not keys:
        errors.append("trustedPublicKeys must be a non-empty list")
    else:
        for key in keys:
            if not isinstance(key, str) or not key.strip():
                errors.append("empty trusted public key entry")
    prebuilds = doc.get("prebuilds")
    if not isinstance(prebuilds, dict):
        return errors + ["prebuilds must be an object keyed by system tuple"]
    for system in REQUIRED_SYSTEMS:
        entry = prebuilds.get(system)
        if not isinstance(entry, dict):
            errors.append("missing platform tuple %r" % system)
            continue
        url = entry.get("url")
        if not isinstance(url, str) or not url:
            errors.append("%s: missing url" % system)
        else:
            reason = _mutable_url_reason(url)
            if reason is not None:
                errors.append("%s: %s: %s" % (system, reason, url))
        sha256 = entry.get("sha256")
        if not isinstance(sha256, str) or SHA256_RE.match(sha256) is None:
            errors.append("%s: bad sha256 (want 64 lowercase hex chars)" % system)
        closure = entry.get("closureBytes")
        if not isinstance(closure, int) or isinstance(closure, bool) or closure <= 0:
            errors.append("%s: empty closure metadata (closureBytes > 0 required)" % system)
        smoke = entry.get("smoke")
        if not isinstance(smoke, dict):
            errors.append("%s: missing smoke descriptor" % system)
        else:
            for field in ("command", "expect"):
                value = smoke.get(field)
                if not isinstance(value, str) or not value.strip():
                    errors.append("%s: empty smoke.%s" % (system, field))
    for system in sorted(prebuilds):
        if system not in REQUIRED_SYSTEMS:
            errors.append("unexpected platform tuple %r" % system)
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
    print("static-prebuild manifest OK")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
