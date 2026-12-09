#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""T1/T1b: pre-compile normalize tool Paths_$out to drv-declared out.

Nix Darwin/--check hash-rewrites scratch $out after compile, leaving tool
Paths_*.hi src_hash stamped from scratch-hash source while final .hs embeds
the declared out. Normalize Cabal-generated tool Paths_*.hs to the
drv-declared output path *before* ghc so src_hash matches post-rewrite.

T1 (162500Z ACCEPT): Paths_alex / Paths_happy / Paths_hsc2hs / Paths_happy_lib.
T1b (192500Z ACCEPT-WITH-ERRATA): also Paths_haddock_api / Paths_hpc_bin.
Does NOT broaden Cabal Option A (eeee). Does NOT alter L1.

Declared out MUST come from .drv parse (or explicit test kwarg). Never treat
rewritten `$out` alone as declared under --check. Self `drvPath` cannot be
baked into the derivation (hash fixed-point / infinite recursion); baking a
pre-overrideAttrs drv binds the wrong out. Production therefore discovers the
matching oracle `.drv` by equating live `$out` to either Derive(out) (first
build) or Nix `makeFallbackPath` scratch (Darwin --check), then parses that
`.drv`. Optional `GHC_JVM_ORACLE_DRV` overrides discovery for tests.
"""
from __future__ import annotations

import hashlib
import glob
import os
import re
from pathlib import Path

ORACLE_OUT_NAME = "ghc-jvm-native-oracle-9.14"
ORACLE_STORE_RE = re.compile(
    rf"/nix/store/[0-9a-z]{{32}}-{re.escape(ORACLE_OUT_NAME)}"
)
DRV_OUT_RE = re.compile(
    rf'Derive\(\[\("out","(/nix/store/[0-9a-z]{{32}}-{re.escape(ORACLE_OUT_NAME)})"'
)
TOOL_PATHS_BASENAMES = frozenset(
    {
        "Paths_alex.hs",
        "Paths_happy.hs",
        "Paths_hsc2hs.hs",
        "Paths_happy_lib.hs",
        # T1b: same sticky class as T1 tools (170000Z / 171000Z / 192500Z).
        "Paths_haddock_api.hs",
        "Paths_hpc_bin.hs",
    }
)
_NIX32 = "0123456789abcdfghijklmnpqrsvwxyz"
_STORE_PREFIX = "/nix/store/"


def is_tool_paths_hs_name(name: str) -> bool:
    return os.path.basename(name) in TOOL_PATHS_BASENAMES


def _nix32_encode(data: bytes) -> str:
    """BaseNix32::encode (Nix store-path digest alphabet)."""
    length = (len(data) * 8 - 1) // 5 + 1
    chars: list[str] = []
    for n in range(length - 1, -1, -1):
        b = n * 5
        i = b // 8
        j = b % 8
        c = (data[i] >> j) & 0xFF
        if i < len(data) - 1:
            c |= (data[i + 1] << (8 - j)) & 0xFF
        chars.append(_NIX32[c & 31])
    return "".join(chars)


def _compress_hash(digest: bytes, new_size: int = 20) -> bytes:
    out = bytearray(new_size)
    for i, b in enumerate(digest):
        out[i % new_size] ^= b
    return bytes(out)


def make_fallback_scratch(drv_path: str, declared_out: str) -> str:
    """Replicate Nix DerivationBuilderImpl::makeFallbackPath(StorePath).

    Used under Darwin ``--check`` when the builder ``$out`` is the scratch
    path while the ``.drv`` still names the declared out.
    """
    if not drv_path.startswith(_STORE_PREFIX) or not declared_out.startswith(
        _STORE_PREFIX
    ):
        raise ValueError("drv_path and declared_out must be /nix/store paths")
    drv_ss = drv_path[len(_STORE_PREFIX) :]
    declared_ss = declared_out[len(_STORE_PREFIX) :]
    if "-" not in declared_ss:
        raise ValueError("declared_out missing name")
    name = declared_ss.split("-", 1)[1]
    path_type = f"rewrite:{drv_ss}:{declared_ss}"
    # makeStorePath(type, Hash(SHA256 zeros).to_string(Base16, includeAlgo=true), name)
    fingerprint = f"{path_type}:sha256:{'0' * 64}:/nix/store:{name}"
    digest = hashlib.sha256(fingerprint.encode("utf-8")).digest()
    h = _nix32_encode(_compress_hash(digest))
    return f"/nix/store/{h}-{name}"


def resolve_declared_out_from_drv(drv_path: str) -> str:
    """Parse official out path from a Nix .drv. Never use rewritten $out env."""
    p = Path(drv_path)
    if not p.is_file():
        raise ValueError(f"oracle drv missing: {drv_path}")
    text = p.read_text(encoding="utf-8", errors="replace")
    m = DRV_OUT_RE.search(text)
    if not m:
        raise ValueError(f"oracle drv has no out path for {ORACLE_OUT_NAME}")
    return m.group(1)


def iter_oracle_drv_declared_pairs(
    store_glob: str | None = None,
) -> list[tuple[str, str]]:
    pattern = store_glob or f"/nix/store/*-{ORACLE_OUT_NAME}.drv"
    pairs: list[tuple[str, str]] = []
    for drv in sorted(glob.glob(pattern)):
        try:
            pairs.append((drv, resolve_declared_out_from_drv(drv)))
        except ValueError:
            continue
    return pairs


def resolve_declared_out_from_live_out(
    live_out: str,
    *,
    store_glob: str | None = None,
) -> str:
    """Map builder ``$out`` to drv-declared out via Derive(out) or scratch.

    First build: ``live_out`` equals some oracle ``.drv`` Derive out.
    Darwin ``--check``: ``live_out`` equals ``makeFallbackPath(drv, declared)``.
    Never returns a bare unmatched ``live_out``.
    """
    live = live_out.rstrip("/")
    if not live.startswith(_STORE_PREFIX) or ORACLE_OUT_NAME not in live:
        raise ValueError("live_out must be an oracle store path")
    hits: list[str] = []
    for drv, declared in iter_oracle_drv_declared_pairs(store_glob):
        if declared == live:
            hits.append(declared)
            continue
        try:
            if make_fallback_scratch(drv, declared) == live:
                hits.append(declared)
        except ValueError:
            continue
    uniq = sorted(set(hits))
    if len(uniq) == 1:
        return uniq[0]
    if not uniq:
        raise ValueError(
            f"no oracle .drv matches live_out as declared or makeFallbackPath scratch: {live}"
        )
    raise ValueError(f"ambiguous oracle declared_out for live_out={live}: {uniq}")


def resolve_declared_out(declared_out: str | None = None) -> str:
    if declared_out:
        if (
            not declared_out.startswith(_STORE_PREFIX)
            or ORACLE_OUT_NAME not in declared_out
        ):
            raise ValueError("declared_out must be an oracle store path")
        return declared_out.rstrip("/")
    drv = os.environ.get("GHC_JVM_ORACLE_DRV", "")
    if drv:
        return resolve_declared_out_from_drv(drv)
    live = os.environ.get("out", "")
    if not live:
        raise ValueError(
            "GHC_JVM_ORACLE_DRV unset, declared_out not provided, and out unset"
        )
    return resolve_declared_out_from_live_out(live)


def normalize_tool_paths_hs_text(text: str, declared_out: str) -> tuple[str, int]:
    """Replace any oracle store root with declared_out. Returns (text, n)."""
    count = 0
    root = declared_out.rstrip("/")

    def _sub(_m: re.Match[str]) -> str:
        nonlocal count
        count += 1
        return root

    return ORACLE_STORE_RE.sub(_sub, text), count


def rewrite_tool_paths_hs_file(path: str | Path, declared_out: str) -> dict:
    p = Path(path)
    if not p.is_file() or not is_tool_paths_hs_name(p.name):
        return {
            "path": str(p),
            "rewritten": False,
            "replacements": 0,
            "reason": "not_tool_paths_hs",
        }
    raw = p.read_text(encoding="utf-8", errors="surrogateescape")
    new, n = normalize_tool_paths_hs_text(raw, declared_out)
    if n == 0:
        return {
            "path": str(p),
            "rewritten": False,
            "replacements": 0,
            "reason": "no_oracle_store",
        }
    if new == raw:
        return {
            "path": str(p),
            "rewritten": False,
            "replacements": 0,
            "reason": "already_declared",
        }
    p.write_text(new, encoding="utf-8", errors="surrogateescape")
    return {"path": str(p), "rewritten": True, "replacements": n, "reason": "ok"}


def collect_idirs_from_argv(argv: list[str], cwd: str) -> list[str]:
    dirs: list[str] = []
    seen: set[str] = set()
    i = 0
    while i < len(argv):
        a = argv[i]
        raw: str | None = None
        if a == "-i" and i + 1 < len(argv) and not argv[i + 1].startswith("-"):
            raw = argv[i + 1]
            i += 2
        elif a.startswith("-i") and len(a) > 2 and not a.startswith("-i@"):
            raw = a[2:]
            i += 1
        else:
            i += 1
            continue
        if raw is None:
            continue
        path = raw if os.path.isabs(raw) else os.path.join(cwd, raw)
        try:
            real = os.path.realpath(path)
        except OSError:
            continue
        if not os.path.isdir(real) or real in seen:
            continue
        seen.add(real)
        dirs.append(real)
    return dirs


def is_paths_module_token(tok: str) -> bool:
    if not tok or tok.startswith("-") or tok.startswith("@"):
        return False
    if "/" in tok or "\\" in tok or "." in tok:
        return False
    return tok.startswith("Paths_") and tok[6:].replace("_", "").isalnum()


def collect_tool_paths_hs_from_argv(argv: list[str], cwd: str) -> list[str]:
    found: list[str] = []
    seen: set[str] = set()

    def _add(path: str) -> None:
        try:
            real = os.path.realpath(path)
        except OSError:
            return
        if real in seen or not os.path.isfile(real):
            return
        if not is_tool_paths_hs_name(real):
            return
        seen.add(real)
        found.append(real)

    for a in argv:
        if not a or a.startswith("-") or a.startswith("@"):
            continue
        if a.endswith(".hs") and is_tool_paths_hs_name(a):
            path = a if os.path.isabs(a) else os.path.join(cwd, a)
            _add(path)

    idirs = collect_idirs_from_argv(argv, cwd)
    for d in idirs:
        try:
            for name in os.listdir(d):
                if is_tool_paths_hs_name(name):
                    _add(os.path.join(d, name))
        except OSError:
            continue

    for a in argv:
        if not is_paths_module_token(a):
            continue
        hs_name = a + ".hs"
        if not is_tool_paths_hs_name(hs_name):
            continue
        for d in idirs:
            _add(os.path.join(d, hs_name))

    return found


def normalize_tool_paths_hs_to_declared_out(
    argv: list[str],
    cwd: str,
    *,
    declared_out: str | None = None,
) -> list[dict]:
    """Rewrite tool Paths_*.hs compile inputs to drv-declared out.

    ``declared_out`` is for unit tests. Production resolves via optional
    GHC_JVM_ORACLE_DRV or live ``$out`` → matching ``.drv`` parse. Never
    treats an unmatched ``$out`` as declared.
    """
    # w258-09: collect first. Most invocations reference no tool
    # Paths_*.hs inputs, so there is nothing to rewrite and no reason to
    # resolve (resolution needs a store .drv glob that is empty inside
    # the Linux Nix sandbox; resolving first killed every sandboxed
    # invocation -- including pure-query probes -- with ValueError).
    paths = collect_tool_paths_hs_from_argv(argv, cwd)
    if not paths:
        return []
    try:
        declared = resolve_declared_out(declared_out)
    except ValueError:
        # w258-09: the declared out is unresolvable (sandboxed builder
        # with no oracle .drv visible). Leave inputs byte-identical
        # instead of crashing: for a normal build live $out IS the
        # declared out, so the rewrite would be identity and the bytes
        # match a non-sandboxed build exactly. A --check mismatch still
        # surfaces loudly at output comparison; it is never shipped.
        # resolve_declared_out* itself stays fail-closed (see the
        # negative resolve tests).
        return []
    results: list[dict] = []
    for path in paths:
        results.append(rewrite_tool_paths_hs_file(path, declared))
    return results
