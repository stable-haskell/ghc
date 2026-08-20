#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fail closed unless cabal-install 3.17.0.1 is hash-bound to cabal-src."""
from __future__ import annotations

import hashlib
import json
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
MANIFEST = ROOT / "artifacts/cabal-install-317/manifest.json"
SCHEMA = ROOT / "schemas/cabal-install-317-artifact.schema.json"
SOURCES = ROOT / "sources/manifest.json"
EXPECTED_REV = "01d053ac98e93b24f2f93234f0dbf185c63f1a88"
EXPECTED_NAR = "sha256-7Xz2Cfwn/VPacFSK/blFela2lbfo+QN7luR51l6RLL0="
EXPECTED_VERSION = "3.17.0.1"


def sha256_file(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        for chunk in iter(lambda: handle.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def load_json(path: Path) -> dict:
    return json.loads(path.read_text(encoding="utf-8"))


def verify(manifest_path: Path = MANIFEST) -> list[str]:
    errors: list[str] = []
    if not manifest_path.is_file():
        return [f"missing artifact manifest {manifest_path}"]
    manifest = load_json(manifest_path)
    sources = load_json(SOURCES)
    cabal = next(s for s in sources["sources"] if s["id"] == "cabal-src")
    schema = load_json(SCHEMA)
    try:
        import jsonschema  # type: ignore
    except ImportError:
        jsonschema = None
    if jsonschema is not None:
        try:
            jsonschema.validate(instance=manifest, schema=schema)
        except Exception as exc:
            errors.append(f"schema: {exc}")
    else:
        for key in schema["required"]:
            if key not in manifest:
                errors.append(f"missing field {key}")
    if manifest.get("cabal_src_rev") != EXPECTED_REV:
        errors.append("cabal_src_rev is not 01d053ac98e93b24f2f93234f0dbf185c63f1a88")
    if manifest.get("cabal_src_rev") != cabal.get("rev"):
        errors.append("manifest cabal_src_rev does not match sources/manifest.json")
    if manifest.get("cabal_src_nar_hash") != EXPECTED_NAR:
        errors.append("cabal_src_nar_hash mismatch")
    if manifest.get("cabal_src_nar_hash") != cabal.get("nar_hash"):
        errors.append("manifest cabal_src_nar_hash does not match sources/manifest.json")
    if manifest.get("cabal_version") != EXPECTED_VERSION:
        errors.append("cabal_version is not 3.17.0.1")
    if manifest.get("network") != "disabled":
        errors.append("network must be disabled")
    if manifest.get("build_offline") is not True:
        errors.append("build_offline must be true")
    if manifest.get("accepts_with_compiler") is not True:
        errors.append("accepts_with_compiler must be true")
    if manifest.get("accepts_with_build_compiler") is not True:
        errors.append("accepts_with_build_compiler must be true")
    binary = ROOT / str(manifest.get("binary_path") or "")
    if not binary.is_file():
        errors.append(f"binary missing {binary}")
        return errors
    digest = sha256_file(binary)
    expected = manifest.get("binary_sha256")
    if digest != expected:
        errors.append(f"binary sha256 mismatch got {digest} expected {expected}")
    try:
        numeric = subprocess.run(
            [str(binary), "--numeric-version"],
            check=False,
            capture_output=True,
            text=True,
        )
    except OSError as exc:
        errors.append(f"cannot execute binary: {exc}")
        return errors
    if numeric.returncode != 0:
        errors.append(f"cabal --numeric-version exit {numeric.returncode}")
    elif numeric.stdout.strip() != EXPECTED_VERSION:
        errors.append(
            f"cabal --numeric-version {numeric.stdout.strip()!r} != {EXPECTED_VERSION}"
        )
    help_proc = subprocess.run(
        [str(binary), "build", "--help"],
        check=False,
        capture_output=True,
        text=True,
    )
    help_text = (help_proc.stdout or "") + (help_proc.stderr or "")
    if "--with-compiler" not in help_text:
        errors.append("cabal build --help does not list --with-compiler")
    if "--with-build-compiler" not in help_text:
        errors.append("cabal build --help does not list --with-build-compiler")
    return errors


def main() -> int:
    errors = verify()
    if errors:
        print("cabal-install 3.17.0.1 provenance FAILED", file=sys.stderr)
        for item in errors:
            print(f"- {item}", file=sys.stderr)
        return 2
    print("cabal-install 3.17.0.1 provenance passed")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
