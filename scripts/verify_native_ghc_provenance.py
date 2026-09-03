#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fail closed unless the native GHC oracle binary is hash-bound to the pin."""
from __future__ import annotations

import hashlib
import json
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
MANIFEST = ROOT / "artifacts/native-ghc/manifest.json"
SCHEMA = ROOT / "schemas/native-ghc-artifact.schema.json"
SOURCES = ROOT / "sources/manifest.json"
PLACEHOLDER = "GIT_COMMIT_ID"
HOST_CACHE_MARKER = ".cache/ghc-native"


class OracleGhcError(RuntimeError):
    """Native oracle GHC is missing, unbound, or fails the manifest hash."""


def sha256_file(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        for chunk in iter(lambda: handle.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def load_json(path: Path) -> dict:
    return json.loads(path.read_text(encoding="utf-8"))


def manifest_binary_path(manifest: dict) -> Path:
    raw = str(manifest.get("binary_path") or "")
    path = Path(raw)
    if not path.is_absolute():
        path = ROOT / path
    return path


def is_host_cache_binary(path: Path | str) -> bool:
    return HOST_CACHE_MARKER in Path(path).as_posix()


def resolve_oracle_ghc(
    *,
    override: Path | str | None = None,
    manifest_path: Path = MANIFEST,
) -> Path:
    """Return the compiler named by artifacts/native-ghc/manifest.json.

    The live file SHA-256 must match the manifest. The Goal 0000 host
    binary under .cache/ghc-native is never accepted. An explicit
    --ghc / GHC_ORACLE override is accepted only when it is the bound
    binary_path.
    """
    errors = verify(manifest_path)
    if errors:
        raise OracleGhcError("native GHC provenance failed: " + "; ".join(errors))
    manifest = load_json(manifest_path)
    bound = manifest_binary_path(manifest)
    if is_host_cache_binary(bound):
        raise OracleGhcError(
            "manifest binary_path is the unbound host .cache/ghc-native compiler"
        )
    if override is not None and str(override) != "":
        candidate = Path(override)
        if is_host_cache_binary(candidate):
            raise OracleGhcError(
                f"refusing unbound host binary {candidate}: "
                ".cache/ghc-native is not bound by the manifest"
            )
        try:
            same = candidate.resolve() == bound.resolve()
        except OSError:
            same = False
        if not same:
            raise OracleGhcError(
                f"override {candidate} is not bound by "
                f"artifacts/native-ghc/manifest.json ({bound})"
            )
    digest = sha256_file(bound)
    expected = manifest.get("binary_sha256")
    if digest != expected:
        raise OracleGhcError(
            f"live binary sha256 mismatch got {digest} expected {expected}"
        )
    return bound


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
    binary = manifest_binary_path(manifest)
    if not binary.is_file():
        errors.append(f"binary missing {binary}")
    else:
        digest = sha256_file(binary)
        expected = manifest.get("binary_sha256")
        if digest != expected:
            errors.append(f"binary sha256 mismatch got {digest} expected {expected}")

    # review-646 P1-3: Goal 0020's completion record states the standing
    # tripwire compares every future realization to binary_sha256 *and the
    # subtree hashes*. This verifier only ever hashed the binary, so the
    # recorded tripwire was weaker than the record claimed. Checking the
    # subtrees makes the claim true rather than softening it, and it is the
    # part that would catch a lib/ regression like the C3-HOST-LINK pair's.
    # Fails closed: an absent subtree is a named error, never an exception.
    errors.extend(_verify_subtrees(manifest))
    return errors


def _verify_subtrees(manifest: dict) -> list[str]:
    """Hash each recorded subtree of the bound output against the manifest."""
    errors: list[str] = []
    repro = manifest.get("reproducibility") or {}
    subtrees = repro.get("subtree_sha256_sri") or {}
    out = manifest.get("nix_output_path")
    if not subtrees or not out:
        return errors
    for name, expected_sri in sorted(subtrees.items()):
        sub = Path(out) / name
        if not sub.exists():
            errors.append(f"subtree missing {sub}")
            continue
        proc = subprocess.run(
            ["nix", "hash", "path", "--type", "sha256", "--sri", str(sub)],
            capture_output=True, text=True,
        )
        if proc.returncode != 0:
            errors.append(f"subtree hash failed {name}: {proc.stderr.strip()[:120]}")
            continue
        got = proc.stdout.strip()
        if got != expected_sri:
            errors.append(f"subtree {name} sri mismatch got {got} expected {expected_sri}")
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
