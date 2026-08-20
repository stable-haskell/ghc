#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Verify source and profile pins. Fail closed on origin or hash mismatch."""
from __future__ import annotations

import argparse
import hashlib
import json
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
MANIFEST = ROOT / "sources/manifest.json"
PROFILE = ROOT / "profiles/initial-profile.json"
FLAKE_LOCK = ROOT / "flake.lock"
SOURCE_SCHEMA = ROOT / "schemas/source-manifest.schema.json"
PROFILE_SCHEMA = ROOT / "schemas/profile.schema.json"


def load_json(path: Path) -> object:
    return json.loads(path.read_text(encoding="utf-8"))


def try_jsonschema(schema_path: Path, instance: object, label: str, errors: list[str]) -> None:
    try:
        import jsonschema  # type: ignore
    except ImportError:
        return
    try:
        jsonschema.validate(instance=instance, schema=load_json(schema_path))
    except Exception as exc:  # jsonschema.ValidationError
        errors.append(f"{label} schema: {exc}")


def flake_nodes(lock: dict) -> dict:
    return lock.get("nodes", {})


EMPTY_01_INDEX_TAR_SHA256 = "84ff92691f909a05b224e1c56abb4864f01b4f8e3c854e4bb4c7baf1d3f6d652"
EMPTY_01_INDEX_TAR_BYTES = 10240


def check_index_not_used(manifest: dict, errors: list[str]) -> None:
    idx = next((s for s in manifest["sources"] if s["id"] == "cabal-index-state"), None)
    if idx is None:
        errors.append("missing cabal-index-state")
        return
    if idx.get("classification") != "not-used":
        errors.append("cabal-index-state must be classified not-used for this compiler")
    if idx.get("kind") != "cabal-index-state":
        errors.append("cabal-index-state kind must remain cabal-index-state")
    if idx.get("sha256") is not None or idx.get("nar_hash") is not None:
        errors.append("not-used cabal-index-state must not carry index hashes")
    if idx.get("role") == "cabal-hackage-index":
        errors.append("cabal-index-state must not pretend to be the CI Hackage index")
    stamp = next((s for s in manifest["sources"] if s["id"] == "empty-01-index-stamp"), None)
    if stamp is None:
        errors.append("missing empty-01-index-stamp")
        return
    if stamp.get("kind") != "empty-archive-stamp":
        errors.append("empty-01-index-stamp kind must be empty-archive-stamp")
    if stamp.get("classification") != "makefile-stamp":
        errors.append("empty-01-index-stamp must be classified makefile-stamp")
    expected = hashlib.sha256(b"\0" * EMPTY_01_INDEX_TAR_BYTES).hexdigest()
    if expected != EMPTY_01_INDEX_TAR_SHA256:
        errors.append("internal empty 01-index tar digest mismatch")
    if stamp.get("sha256") != EMPTY_01_INDEX_TAR_SHA256:
        errors.append(
            "empty-01-index-stamp sha256 is not the actual empty tar RECORDSIZE digest"
        )


def check_forbidden(manifest: dict, errors: list[str]) -> None:
    forbidden = tuple(manifest["forbidden_origins"])
    blob = json.dumps(manifest)
    for origin in forbidden:
        if origin in blob:
            # The forbidden list itself contains the string; ignore that.
            continue
    for src in manifest["sources"]:
        origin = src.get("origin") or ""
        for bad in forbidden:
            if bad in origin:
                errors.append(f"forbidden origin in {src['id']}: {origin}")


def check_profile(manifest: dict, profile: dict, errors: list[str]) -> None:
    if profile.get("profile_id") != manifest.get("profile_id"):
        errors.append("profile_id mismatch between sources/manifest.json and profiles/initial-profile.json")
    if profile.get("ghc_origin") != "https://github.com/stable-haskell/ghc":
        errors.append("profile ghc_origin must be https://github.com/stable-haskell/ghc")
    ghc = next((s for s in manifest["sources"] if s["id"] == "ghc-src"), None)
    if ghc is None:
        errors.append("missing ghc-src in source manifest")
        return
    if profile.get("ghc_rev") != ghc.get("rev"):
        errors.append("profile ghc_rev does not match ghc-src rev")
    if ghc.get("origin") != "https://github.com/stable-haskell/ghc":
        errors.append("ghc-src origin must be https://github.com/stable-haskell/ghc")
    if not ghc.get("immutable"):
        errors.append("ghc-src must be immutable")
    if profile.get("integration_route") != "in-tree-backend-hook":
        errors.append("initial integration_route must be in-tree-backend-hook")
    if profile.get("machine_model") != "jvm64":
        errors.append("machine_model must be jvm64")


def write_hashes(manifest: dict) -> None:
    if not FLAKE_LOCK.is_file():
        raise SystemExit("cannot --write-hashes without flake.lock")
    lock = load_json(FLAKE_LOCK)
    nodes = flake_nodes(lock)
    changed = False
    for src in manifest["sources"]:
        name = src.get("flake_input")
        if not name:
            continue
        locked = nodes.get(name, {}).get("locked", {})
        if not locked:
            continue
        if locked.get("rev") and src.get("rev") != locked["rev"]:
            if src.get("rev") is None:
                src["rev"] = locked["rev"]
                changed = True
            elif src["rev"] != locked["rev"] and src["id"] != "nixpkgs":
                raise SystemExit(
                    f"refusing to overwrite {src['id']} rev {src['rev']} with {locked['rev']}"
                )
            elif src["id"] == "nixpkgs":
                src["rev"] = locked["rev"]
                src["ref"] = locked.get("ref", src.get("ref"))
                changed = True
        if locked.get("narHash") and src.get("nar_hash") != locked["narHash"]:
            src["nar_hash"] = locked["narHash"]
            changed = True
    if changed:
        MANIFEST.write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
        print("updated sources/manifest.json hashes from flake.lock")
    else:
        print("source hashes already matched flake.lock")


def check_flake(manifest: dict, require_hashes: bool, errors: list[str]) -> None:
    if not FLAKE_LOCK.is_file():
        errors.append("flake.lock missing")
        return
    lock = load_json(FLAKE_LOCK)
    nodes = flake_nodes(lock)
    ghc = nodes.get("ghc-src", {}).get("locked", {})
    if ghc.get("type") != "github" or ghc.get("owner") != "stable-haskell" or ghc.get("repo") != "ghc":
        errors.append(
            f"ghc-src lock must be github:stable-haskell/ghc, got {ghc.get('type')}:{ghc.get('owner')}/{ghc.get('repo')}"
        )
    for src in manifest["sources"]:
        name = src.get("flake_input")
        if not name:
            continue
        node = nodes.get(name)
        if node is None:
            errors.append(f"flake.lock missing input {name}")
            continue
        locked = node.get("locked", {})
        if src.get("rev") and locked.get("rev") and src["rev"] != locked["rev"]:
            errors.append(
                f"{src['id']}: manifest rev {src['rev']} != flake.lock rev {locked.get('rev')}"
            )
        nar = locked.get("narHash")
        if require_hashes:
            if not nar:
                errors.append(f"{src['id']}: flake.lock has no narHash")
            elif not src.get("nar_hash"):
                errors.append(f"{src['id']}: manifest nar_hash is empty")
            elif src["nar_hash"] != nar:
                errors.append(
                    f"{src['id']}: manifest nar_hash {src['nar_hash']} != flake.lock {nar}"
                )


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument(
        "--require-hashes",
        action="store_true",
        help="require flake.lock and matching nar_hash fields",
    )
    parser.add_argument(
        "--write-hashes",
        action="store_true",
        help="copy nixpkgs/git narHash and nixpkgs rev from flake.lock into the manifest",
    )
    args = parser.parse_args()
    errors: list[str] = []
    manifest = load_json(MANIFEST)
    if args.write_hashes:
        write_hashes(manifest)
        manifest = load_json(MANIFEST)
    profile = load_json(PROFILE)
    try_jsonschema(SOURCE_SCHEMA, manifest, "source-manifest", errors)
    try_jsonschema(PROFILE_SCHEMA, profile, "profile", errors)
    check_forbidden(manifest, errors)
    check_profile(manifest, profile, errors)
    check_index_not_used(manifest, errors)
    check_flake(manifest, args.require_hashes, errors)
    if errors:
        print("source verification FAILED", file=sys.stderr)
        for err in errors:
            print(f"- {err}", file=sys.stderr)
        return 1
    print("source verification passed")
    print(f"profile {profile['profile_id']}")
    print(f"ghc {profile['ghc_rev']}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
