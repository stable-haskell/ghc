# SPDX-License-Identifier: Apache-2.0
"""Pinned native-GHC tool bindings used by sandboxed differential tests.

The tool list records the immutable Nix-store invocations and resolved targets
observed in the passing GHC 9.14 / Darwin native-reference profile. Callers
must still provide their pinned GHC path and expected GHC SHA-256. This module
adds only literal process-exec rules for the listed compiler tools; it never
widens a store-directory rule or changes the caller's read/write/network
policy. The caller owns admission and should bind both input and output files
with its existing test receipt helpers.

Typical use from an admitted test setup::

    profile = build_profile(caller_profile, output_profile,
                            ghc=PINNED_GHC,
                            expected_ghc_sha256=PINNED_GHC_SHA256)
    # Run the unchanged native GHC argv under `profile`.

This is setup support, not a native differential result or an admission gate.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import stat
from pathlib import Path


class BindingError(ValueError):
    """The caller profile or pinned tool binding is incomplete or changed."""


# (tool name, argv[0] invocation, canonical executable, canonical SHA-256).
# In particular, the Darwin cctools `otool` multicall path resolves to LLVM's
# llvm-objdump; retaining both spellings is required by the observed GHC path.
TOOL_BINDINGS = (
    ("clang", "/nix/store/6kn9qvn44svacm5n7w8drhn2ajs539b2-clang-21.1.8/bin/clang", "/nix/store/6kn9qvn44svacm5n7w8drhn2ajs539b2-clang-21.1.8/bin/clang-21", "317bc9e7c0768d3c1b812c4c032bdf88b58045e1567294b6ac56cf9e24951bb9"),
    ("clang", "/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang", "/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang", "e9df60878ae974e7c475fd921f33cc819c04e569c2162e38b0070ef31edba68d"),
    ("clang++", "/nix/store/6kn9qvn44svacm5n7w8drhn2ajs539b2-clang-21.1.8/bin/clang++", "/nix/store/6kn9qvn44svacm5n7w8drhn2ajs539b2-clang-21.1.8/bin/clang++", "631f2dc6570888564d5c262711c7c23de53c2728c0206852301f07516c2c33f5"),
    ("clang++", "/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang++", "/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang++", "0fb8705e7de8c190f49dea8454aea7d6f7386ba2e779f0b4ceefac1904d82f16"),
    ("ld", "/nix/store/f6dkmdwlp22h9pywjfq8kxpkkbxwhjag-cctools-binutils-darwin-1010.6/bin/ld", "/nix/store/xh2h10iaw1zpvqj8cx7khjf2qijfc69b-ld64-957.1/bin/ld", "e19d118dac38cf2ae9deca1edf3bdd612c1f18596ed09b6f7f0618bd0c59beab"),
    ("ld", "/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/ld", "/nix/store/p71qzbmd6bdslzcp7z9dbh1d0yxzaapa-cctools-binutils-darwin-wrapper-1010.6/bin/ld", "bd5aacaf662a3241840107bb7d76b76441b59e911362b26f38303ab311496d7e"),
    ("ld", "/nix/store/p71qzbmd6bdslzcp7z9dbh1d0yxzaapa-cctools-binutils-darwin-wrapper-1010.6/bin/ld", "/nix/store/p71qzbmd6bdslzcp7z9dbh1d0yxzaapa-cctools-binutils-darwin-wrapper-1010.6/bin/ld", "bd5aacaf662a3241840107bb7d76b76441b59e911362b26f38303ab311496d7e"),
    ("ld", "/nix/store/xh2h10iaw1zpvqj8cx7khjf2qijfc69b-ld64-957.1/bin/ld", "/nix/store/xh2h10iaw1zpvqj8cx7khjf2qijfc69b-ld64-957.1/bin/ld", "e19d118dac38cf2ae9deca1edf3bdd612c1f18596ed09b6f7f0618bd0c59beab"),
    ("ar", "/nix/store/55dvbw4r7d7kga9l6yvwnn7g2yq8ss7k-cctools-1010.6/bin/ar", "/nix/store/55dvbw4r7d7kga9l6yvwnn7g2yq8ss7k-cctools-1010.6/bin/ar", "136aa2de022b9f83887fd1d0d9e669e68d168939fe9a2be4f52c8ad6724b038a"),
    ("ar", "/nix/store/f6dkmdwlp22h9pywjfq8kxpkkbxwhjag-cctools-binutils-darwin-1010.6/bin/ar", "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llvm-ar", "8b42390352284d444b2ca9dc3d0e84589c7c11ae675b2d5817cf8196db95f4f5"),
    ("ar", "/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/ar", "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llvm-ar", "8b42390352284d444b2ca9dc3d0e84589c7c11ae675b2d5817cf8196db95f4f5"),
    ("ar", "/nix/store/p71qzbmd6bdslzcp7z9dbh1d0yxzaapa-cctools-binutils-darwin-wrapper-1010.6/bin/ar", "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llvm-ar", "8b42390352284d444b2ca9dc3d0e84589c7c11ae675b2d5817cf8196db95f4f5"),
    ("ranlib", "/nix/store/55dvbw4r7d7kga9l6yvwnn7g2yq8ss7k-cctools-1010.6/bin/ranlib", "/nix/store/mg012mqfkjphffi1rfbvry2qjc03wqpf-cctools-1010.6-libtool/bin/libtool", "d78f2781f6c58f436401baf887b6795a3402375e10a0bdcd9f884cc4f7f29061"),
    ("ranlib", "/nix/store/f6dkmdwlp22h9pywjfq8kxpkkbxwhjag-cctools-binutils-darwin-1010.6/bin/ranlib", "/nix/store/mg012mqfkjphffi1rfbvry2qjc03wqpf-cctools-1010.6-libtool/bin/libtool", "d78f2781f6c58f436401baf887b6795a3402375e10a0bdcd9f884cc4f7f29061"),
    ("ranlib", "/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/ranlib", "/nix/store/mg012mqfkjphffi1rfbvry2qjc03wqpf-cctools-1010.6-libtool/bin/libtool", "d78f2781f6c58f436401baf887b6795a3402375e10a0bdcd9f884cc4f7f29061"),
    ("ranlib", "/nix/store/p71qzbmd6bdslzcp7z9dbh1d0yxzaapa-cctools-binutils-darwin-wrapper-1010.6/bin/ranlib", "/nix/store/mg012mqfkjphffi1rfbvry2qjc03wqpf-cctools-1010.6-libtool/bin/libtool", "d78f2781f6c58f436401baf887b6795a3402375e10a0bdcd9f884cc4f7f29061"),
    ("otool", "/nix/store/55dvbw4r7d7kga9l6yvwnn7g2yq8ss7k-cctools-1010.6/bin/otool", "/nix/store/55dvbw4r7d7kga9l6yvwnn7g2yq8ss7k-cctools-1010.6/bin/otool", "62741926fa385dbaa51b1ca8478d05188fbcba63429ce94dff939ee535004af7"),
    ("otool", "/nix/store/f6dkmdwlp22h9pywjfq8kxpkkbxwhjag-cctools-binutils-darwin-1010.6/bin/otool", "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llvm-objdump", "8742fbe473dea2a295789a9b1345ec286cab9fd6df50e3297af93ec755afc42b"),
    ("install_name_tool", "/nix/store/55dvbw4r7d7kga9l6yvwnn7g2yq8ss7k-cctools-1010.6/bin/install_name_tool", "/nix/store/55dvbw4r7d7kga9l6yvwnn7g2yq8ss7k-cctools-1010.6/bin/install_name_tool", "4e80c4312d19cb565bdc171595945f9fea602c6c3834b661c85eb0bd4a80c7d6"),
    ("install_name_tool", "/nix/store/f6dkmdwlp22h9pywjfq8kxpkkbxwhjag-cctools-binutils-darwin-1010.6/bin/install_name_tool", "/nix/store/55dvbw4r7d7kga9l6yvwnn7g2yq8ss7k-cctools-1010.6/bin/install_name_tool", "4e80c4312d19cb565bdc171595945f9fea602c6c3834b661c85eb0bd4a80c7d6"),
)
TOOL_BINDINGS_SHA256 = "0ed54f688fb2e70a509d557003e59d8b7a91d2f7ae3cb0ac3b6f5d776b381336"

# Exact exec paths needed by the passing constrained retry, with duplicate
# rules collapsed. Every path is backed by one of TOOL_BINDINGS' invocation/
# canonical pairs. Caller-profile rules are preserved byte-for-byte.
EXEC_PATHS = (
    "/nix/store/6kn9qvn44svacm5n7w8drhn2ajs539b2-clang-21.1.8/bin/clang-21",
    "/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang",
    "/nix/store/6kn9qvn44svacm5n7w8drhn2ajs539b2-clang-21.1.8/bin/clang++",
    "/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang++",
    "/nix/store/xh2h10iaw1zpvqj8cx7khjf2qijfc69b-ld64-957.1/bin/ld",
    "/nix/store/p71qzbmd6bdslzcp7z9dbh1d0yxzaapa-cctools-binutils-darwin-wrapper-1010.6/bin/ld",
    "/nix/store/55dvbw4r7d7kga9l6yvwnn7g2yq8ss7k-cctools-1010.6/bin/ar",
    "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llvm-ar",
    "/nix/store/mg012mqfkjphffi1rfbvry2qjc03wqpf-cctools-1010.6-libtool/bin/libtool",
    "/nix/store/55dvbw4r7d7kga9l6yvwnn7g2yq8ss7k-cctools-1010.6/bin/otool",
    "/nix/store/f6dkmdwlp22h9pywjfq8kxpkkbxwhjag-cctools-binutils-darwin-1010.6/bin/otool",
    "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llvm-objdump",
    "/nix/store/55dvbw4r7d7kga9l6yvwnn7g2yq8ss7k-cctools-1010.6/bin/install_name_tool",
)

STORE_ROOT = Path("/nix/store")
_STORE_COMPONENT = re.compile(r"^[0-9abcdfghijklmnpqrsvwxyz]{32}-.+$")
_BROAD_STORE_EXEC = re.compile(
    r'\(allow\s+process-exec\s+\(subpath\s+"?/nix/store/?"?\s*\)\)')


def _sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as stream:
        for chunk in iter(lambda: stream.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _check_store_file(path_text: str, *, expected_sha256: str | None = None) -> Path:
    path = Path(path_text)
    try:
        resolved = path.resolve(strict=True)
        relative = path.relative_to(STORE_ROOT)
    except (OSError, ValueError) as exc:
        raise BindingError(f"tool path is missing or outside /nix/store: {path_text}") from exc
    if not relative.parts or not _STORE_COMPONENT.fullmatch(relative.parts[0]):
        raise BindingError(f"tool path has an invalid Nix store root: {path_text}")
    if not resolved.is_file() or not os.access(resolved, os.X_OK):
        raise BindingError(f"tool target is not an executable file: {path_text}")
    # Check both the invoked path (which may be a multicall symlink) and its
    # resolved target. Nix store objects, package root and bin directories are
    # immutable inputs.
    for candidate in (path, resolved):
        for parent in (candidate if candidate == resolved else candidate.parent,
                       *candidate.parents):
            if parent == STORE_ROOT:
                break
            try:
                mode = parent.stat().st_mode
            except OSError as exc:
                raise BindingError(f"cannot stat tool target: {parent}") from exc
            if mode & (stat.S_IWGRP | stat.S_IWOTH | stat.S_IWUSR):
                raise BindingError(f"tool target is mutable: {parent}")
    if expected_sha256 is not None and _sha256(resolved) != expected_sha256:
        raise BindingError(f"tool SHA-256 changed: {path_text}")
    return resolved


def validate_bindings(*, ghc: Path, expected_ghc_sha256: str) -> None:
    """Check pinned GHC identity and every exact invocation/target binding."""
    if not re.fullmatch(r"[0-9a-f]{64}", expected_ghc_sha256):
        raise BindingError("an expected pinned GHC SHA-256 is required")
    inventory_sha = hashlib.sha256(
        json.dumps(TOOL_BINDINGS, separators=(",", ":")).encode("utf-8")).hexdigest()
    if inventory_sha != TOOL_BINDINGS_SHA256:
        raise BindingError("native compiler tool inventory SHA-256 changed")
    _check_store_file(str(ghc), expected_sha256=expected_ghc_sha256)
    if not TOOL_BINDINGS or not EXEC_PATHS:
        raise BindingError("native compiler tool inventory is empty")

    pair_hashes: dict[str, set[str]] = {}
    required = {"clang", "clang++", "ld", "ar", "ranlib", "otool", "install_name_tool"}
    names: set[str] = set()
    for name, invocation_text, canonical_text, digest in TOOL_BINDINGS:
        names.add(name)
        if not re.fullmatch(r"[0-9a-f]{64}", digest):
            raise BindingError(f"invalid recorded SHA-256 for {name}")
        invocation = _check_store_file(invocation_text)
        canonical = _check_store_file(canonical_text, expected_sha256=digest)
        if invocation.resolve(strict=True) != canonical:
            raise BindingError(f"canonical target disagrees for {name}: {invocation_text}")
        if _sha256(invocation) != digest:
            raise BindingError(f"invocation SHA-256 changed: {invocation_text}")
        pair_hashes.setdefault(invocation_text, set()).add(digest)
        pair_hashes.setdefault(canonical_text, set()).add(digest)
    missing = required - names
    if missing:
        raise BindingError(f"native compiler inventory omits tools: {', '.join(sorted(missing))}")
    if len(EXEC_PATHS) != 13:
        raise BindingError("native compiler executable list differs from the accepted profile")
    for path_text in EXEC_PATHS:
        _check_store_file(path_text)
        if path_text not in pair_hashes:
            raise BindingError(f"exec path has no recorded tool binding: {path_text}")
        if len(pair_hashes[path_text]) != 1:
            raise BindingError(f"exec path has conflicting recorded hashes: {path_text}")
        _check_store_file(path_text, expected_sha256=next(iter(pair_hashes[path_text])))


def build_profile(base_profile: Path, output_profile: Path, *, ghc: Path,
                  expected_ghc_sha256: str) -> Path:
    """Copy a caller profile and append only pinned literal tool exec rules."""
    validate_bindings(ghc=ghc, expected_ghc_sha256=expected_ghc_sha256)
    base_profile = Path(base_profile)
    output_profile = Path(output_profile)
    try:
        base = base_profile.read_bytes()
    except OSError as exc:
        raise BindingError(f"cannot read caller compiler profile: {base_profile}") from exc
    text = base.decode("utf-8")
    if "(deny default)" not in text or "(deny network*)" not in text:
        raise BindingError("caller compiler profile must retain deny-default and deny-network")
    if _BROAD_STORE_EXEC.search(text):
        raise BindingError("caller profile grants broad /nix/store execution")
    lines = set(text.splitlines())
    additions: list[str] = []
    for path_text in EXEC_PATHS:
        rule = f'(allow process-exec (literal "{path_text}"))'
        if rule not in lines:
            additions.append(rule)
            lines.add(rule)
    suffix = "" if text.endswith("\n") else "\n"
    result = text + suffix + "".join(rule + "\n" for rule in additions)
    output_profile.parent.mkdir(parents=True, exist_ok=True)
    output_profile.write_text(result, encoding="utf-8")
    return output_profile
