#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fail closed unless the native GHC oracle binary is hash-bound to the pin."""
from __future__ import annotations

import hashlib
import json
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
MANIFEST = ROOT / "artifacts/native-ghc/manifest.json"
SCHEMA = ROOT / "schemas/native-ghc-artifact.schema.json"
SOURCES = ROOT / "sources/manifest.json"
PLACEHOLDER = "GIT_COMMIT_ID"


def sha256_file(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        for chunk in iter(lambda: handle.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def load_json(path: Path) -> dict:
    return json.loads(path.read_text(encoding="utf-8"))


def placeholder_is_sole_bind(manifest: dict) -> bool:
    commit = manifest.get("project_git_commit_id")
    if commit != PLACEHOLDER:
        return False
    return not (
        manifest.get("binary_sha256")
        and manifest.get("nix_output_hash")
        and manifest.get("ghc_rev")
        and manifest.get("ghc_nar_hash")
    )


def verify(manifest_path: Path = MANIFEST) -> list[str]:
    errors: list[str] = []
    if not manifest_path.is_file():
        return [f"missing artifact manifest {manifest_path}"]
    manifest = load_json(manifest_path)
    sources = load_json(SOURCES)
    ghc = next(s for s in sources["sources"] if s["id"] == "ghc-src")
    schema = load_json(SCHEMA)
    try:
        import jsonschema  # type: ignore
    except ImportError:
        jsonschema = None
    if jsonschema is not None:
        try:
            jsonschema.validate(instance=manifest, schema=schema)
        except Exception as exc:  # jsonschema.ValidationError
            errors.append(f"schema: {exc}")
    else:
        for key in schema["required"]:
            if key not in manifest:
                errors.append(f"missing field {key}")
        if manifest.get("network") != "disabled":
            errors.append("network must be disabled")
        if manifest.get("build_offline") is not True:
            errors.append("build_offline must be true")
    if manifest.get("ghc_rev") != ghc.get("rev"):
        errors.append("manifest ghc_rev does not match sources/manifest.json")
    if manifest.get("ghc_nar_hash") != ghc.get("nar_hash"):
        errors.append("manifest ghc_nar_hash does not match sources/manifest.json")
    if placeholder_is_sole_bind(manifest):
        errors.append("GIT_COMMIT_ID placeholder is not a binary bind")
    binary = ROOT / str(manifest.get("binary_path") or "")
    if not binary.is_file():
        errors.append(f"binary missing {binary}")
    else:
        digest = sha256_file(binary)
        expected = manifest.get("binary_sha256")
        if digest != expected:
            errors.append(f"binary sha256 mismatch got {digest} expected {expected}")
    return errors


def main() -> int:
    errors = verify()
    if errors:
        print("native GHC provenance FAILED", file=sys.stderr)
        for item in errors:
            print(f"- {item}", file=sys.stderr)
        return 2
    print("native GHC provenance passed")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
