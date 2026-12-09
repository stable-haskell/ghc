#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Stackage 9.14 matrix runner (Lane 57; variant count from VARIANT_ORDER).

Stdlib-only CLI that splits the 71-package Stackage 9.14 smoke set
(``docs/reports/stackage-914-conformance.json``) into concurrent shards,
executes one telemetry-sampled probe build plus test-suite run per
``(package, variant)`` cell, and merges shard outputs deterministically.

Variant columns come from ``scripts/compiler_variants.py`` (``VARIANT_ORDER``,
the single source of truth); ``stock`` (unmodified upstream ``ghc-9.14``) is
the ground-truth oracle column. Telemetry comes from real sampled child
processes via ``scripts/flagship_telemetry.py``; cells that were never
executed stay honestly ``PENDING``/``BLOCKED``/``MISSING_SDIST`` with empty
``samples`` (``INV-TEST-002``: never fabricated).

Usage::

    python3 scripts/run_stackage_matrix.py --all --jobs 8 \\
        --out docs/reports/stackage-matrix-runs.json
    python3 scripts/run_stackage_matrix.py --layer L0 --all-layer \\
        --variant stock --variant ghc-ng-ncg --variant temurin-jar \\
        --variant graal-jar --epoch <sha256> \\
        --remote-host x86_64-linux-9 --jobs 8 \\
        --out docs/reports/stackage-matrix-runs.json
    python3 scripts/run_stackage_matrix.py --all --jobs 8 \\
        --variant stock-stable-ghc --variant temurin-jar \\
        --out docs/reports/stackage-matrix-runs.json
    python3 scripts/run_stackage_matrix.py --wave 0..2 --shard 1/4 \\
        --out /tmp/shard1.json
    python3 scripts/run_stackage_matrix.py --merge-shards '/tmp/shard*.json' \\
        --out docs/reports/stackage-matrix-runs.json
    python3 scripts/run_stackage_matrix.py --all --dry-run
    python3 scripts/run_stackage_matrix.py --wave 0 --list-packages
    python3 scripts/run_stackage_matrix.py --layer L0 --all --dry-run \\
        --remote-host x86_64-linux-9
    python3 scripts/run_stackage_matrix.py --wave 0 --list-packages \\
        --remote-host x86_64-linux-9

Note [Probe-kernel build semantics]:
  A matrix cell compiles and runs a small deterministic per-package probe
  kernel (``probe/Main.hs``, pure Haskell printing a seeded checksum line)
  with the variant's toolchain. This exercises the real variant
  compile+run path under telemetry without claiming a full Cabal sdist
  build; full sdist build/test verdicts live in the legacy campaign record
  (``docs/reports/stackage-914-conformance.json``) and are seeded into the
  dashboard as explicitly-marked legacy rows. Every record carries a
  ``note`` stating exactly what ran; ``stock`` is the oracle baseline.
"""

from __future__ import annotations

import argparse
import concurrent.futures
import glob
import hashlib
import json
import math
import os
import shutil
import socket
import subprocess
import sys
import tempfile
import time
from pathlib import Path

try:
    from scripts.compiler_variants import (  # noqa: F401
        COMPILER_VARIANTS,
        VARIANT_BY_KEY,
        VARIANT_ORDER,
        variant_dicts,
    )
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    from compiler_variants import (  # noqa: F401
        COMPILER_VARIANTS,
        VARIANT_BY_KEY,
        VARIANT_ORDER,
        variant_dicts,
    )

try:
    from scripts import flagship_telemetry as _telemetry
except ImportError:
    import flagship_telemetry as _telemetry  # type: ignore[no-redef]

REPO = Path(__file__).resolve().parents[1]
CONFORMANCE_REL = Path("docs/reports/stackage-914-conformance.json")
DEFAULT_OUT_REL = Path("docs/reports/stackage-matrix-runs.json")

# Note [x86_64-linux-9 campaign host]: the Linux L0 campaign (wave 0 /
# all 71 Stackage packages) runs on the Hetzner NixOS builder
# (canonical alias ``x86_64-linux-9``, short form ``linux-9``), reached
# via ``scripts/remote_ssh.sh`` exactly like the Darwin Macs
# (``BatchMode=yes`` keepalives enforced there; the alias rewrite to
# the builder SSH target lives in ``scripts/remote_ssh.py``). ``None``
# means local execution wherever the driver runs. Linux hosts resolve
# ``x86_64-linux`` Nix store and ``stable-ghc-ng-9.14`` compiler paths
# (see :func:`host_os_arch`); real upstream sdist builds plus
# ``exitcode-stdio-1.0`` tests run there with honest
# ``PENDING``/``BLOCKED``/``MISSING_SDIST`` for anything absent (never
# faked ``PASS``).
LINUX_REMOTE_HOST = "x86_64-linux-9"
LINUX_REMOTE_SHORT_ALIAS = "linux-9"
DARWIN_REMOTE_HOSTS = frozenset({
    "aarch64-darwin-3.lan",
    "aarch64-darwin-4.lan",
    "aarch64-darwin-5.lan",
})
SUPPORTED_REMOTE_HOSTS = frozenset(
    {LINUX_REMOTE_HOST, LINUX_REMOTE_SHORT_ALIAS}
    | DARWIN_REMOTE_HOSTS
)

#: Scratch root for the Linux L0 campaign (cf. remote_preflight, which
#: probes ``/build`` on linux-9 and ``/tmp`` on the Darwin Macs).
LINUX_REMOTE_WORK = "/build/jvm-ghc-stackage"
#: Native GHC installed on the Linux-9 builder (``/build`` scratch
#: toolchain, cf. the offline ``/build/cabal-store``): the stock
#: variant resolves ``ghc`` here before falling back to PATH.
LINUX9_NATIVE_GHC_BIN = "/build/linux9-native-ghc/bin/ghc"
#: Historical Darwin campaign scratch root (cf.
#: ``run_stackage_conformance.REMOTE_WORK``).
DARWIN_REMOTE_WORK = "/private/tmp/jvm-ghc-wo-exp3-stackage"


def normalize_remote_host(host: str | None) -> str | None:
    """Canonical ``--remote-host`` (fail closed; ``None`` stays local).

    ``linux-9`` normalizes to ``x86_64-linux-9`` (cf.
    ``remote_ssh.normalize_host_alias``). Anything outside
    ``SUPPORTED_REMOTE_HOSTS`` raises ``ValueError`` so a typo never
    silently targets the wrong machine.
    """
    if host is None:
        return None
    name = str(host).strip()
    if not name:
        return None
    if name == LINUX_REMOTE_SHORT_ALIAS:
        return LINUX_REMOTE_HOST
    if name in SUPPORTED_REMOTE_HOSTS:
        return name
    raise ValueError(
        "unknown --remote-host %r, want one of %s"
        % (host, ", ".join(sorted(SUPPORTED_REMOTE_HOSTS)))
    )


def is_linux_host(host: str | None) -> bool:
    """True when *host* is the Linux builder (after alias normalization)."""
    return normalize_remote_host(host) == LINUX_REMOTE_HOST


def local_os_arch() -> str:
    """``<arch>-<os>`` of the machine executing this driver.

    Normalizes ``arm64`` to ``aarch64`` so local Macs compare equal to
    ``aarch64-darwin`` campaign hosts; pure function of the platform.
    """
    import platform as _platform

    machine = _platform.machine().lower()
    machine = {"arm64": "aarch64"}.get(machine, machine)
    system = {"darwin": "darwin", "linux": "linux"}.get(
        sys.platform, sys.platform
    )
    return "%s-%s" % (machine, system)


def host_os_arch(host: str | None) -> str:
    """``<arch>-<os>`` tag driving store/compiler path resolution.

    ``x86_64-linux`` on the Linux builder, ``aarch64-darwin`` on the
    Macs — the same vocabulary ``remote_preflight`` reports as
    ``os_arch`` — and the local machine's arch when *host* is
    ``None``. Pure function; no host is contacted.
    """
    if host is None:
        return local_os_arch()
    return "x86_64-linux" if is_linux_host(host) else "aarch64-darwin"


def default_remote_work(host: str | None) -> str | None:
    """Campaign scratch root for *host* (``None`` means local scratch).

    ``/build`` on the Linux builder, the historical ``/private/tmp``
    root on the Darwin Macs.
    """
    if host is None:
        return None
    if is_linux_host(host):
        return LINUX_REMOTE_WORK
    return DARWIN_REMOTE_WORK


def remote_nix_store_root(host: str | None) -> str:
    """Nix store root for *host* (``/nix/store`` on every family).

    Arch-aware hook: Linux L0 builds consume the ``x86_64-linux`` Nix
    store while Darwin builds consume the ``aarch64-darwin`` store, so
    callers must resolve per-host rather than hardcoding one family.
    """
    _ = host
    return "/nix/store"


def linux9_native_ghc_bin(host: str | None, prog: str = "ghc") -> str | None:
    """Linux-9 native toolchain path for *prog* (``None`` off linux-9).

    Pure path construction: ``/build/linux9-native-ghc/bin/<prog>`` on
    the canonical Linux builder, ``None`` everywhere else so Darwin
    and local lookups stay exactly the historical ``PATH`` lookup.
    """
    name = str(prog).strip()
    if not name or "/" in name:
        return None
    if not is_linux_host(host):
        return None
    return "/build/linux9-native-ghc/bin/" + name


def remote_toolchain_candidates(
    host: str | None, prog: str
) -> list[str]:
    """Absolute candidate paths for toolchain program *prog* for *host*.

    Probed in order by the caller; the first existing entry wins and a
    missing toolchain stays honestly ``PENDING`` (never invented).
    Linux builders resolve through the standard NixOS profile paths
    (``stable-ghc-ng-9.14`` included) before ``PATH``; local/Darwin
    keeps the historical ``PATH`` lookup unchanged.
    """
    name = str(prog).strip()
    if not name:
        return []
    if "/" in name:
        return [name]
    if is_linux_host(host):
        candidates = [
            "/run/current-system/sw/bin/" + name,
            os.path.expanduser("~/.nix-profile/bin/" + name),
        ]
        native = linux9_native_ghc_bin(host, name) if name == "ghc" else None
        if native is not None:
            candidates.append(native)
        candidates.append(name)
        return candidates
    return [name]


def remote_ssh_argv(host: str, *remote_cmd: str) -> list[str]:
    """argv reaching *host* via ``scripts/remote_ssh.sh``.

    The wrapper enforces ``BatchMode=yes`` plus keepalive/timeout
    discipline; callers must pass the canonical host (never a raw IP).
    """
    resolved = normalize_remote_host(host)
    assert resolved is not None  # fail closed: a host is required here
    return [
        str(REPO / "scripts" / "remote_ssh.sh"),
        resolved,
        *remote_cmd,
    ]


def remote_driver_command(host: str, argv: list[str]) -> list[str]:
    """Re-run-this-driver command for *host* via ``remote_ssh.sh``.

    Forwards the L0 selection flags (``--wave``/``--packages``/``--all``/
    ``--all-layer``/``--epoch``, ``--shard``, ``--jobs``, ``--timeout``,
    ``--out``, ``--variant``, ``--layer``) so an operator on the wrong
    machine gets the exact copy-pasteable remote invocation instead of
    misattributed local results. Pure argv construction; nothing is
    executed.
    """
    forward = {"--wave", "--packages", "--all", "--all-layer", "--epoch",
               "--shard", "--jobs", "--timeout", "--out", "--variant",
               "--layer", "--dry-run", "--check", "--list-packages",
               "--ingest-into"}
    flag_only = {"--all", "--all-layer", "--dry-run", "--check",
                 "--list-packages"}
    forwarded: list[str] = []
    skip_next = False
    for i, token in enumerate(argv):
        if skip_next:
            skip_next = False
            continue
        if token.startswith("--") and "=" in token:
            key = token.split("=", 1)[0]
            if key in forward:
                forwarded.append(token)
            continue
        if token in forward:
            forwarded.append(token)
            if token not in flag_only:
                if i + 1 < len(argv) and not argv[i + 1].startswith("--"):
                    forwarded.append(argv[i + 1])
                    skip_next = True
            continue
    return [
        *remote_ssh_argv(host),
        "python3",
        "scripts/run_stackage_matrix.py",
        *forwarded,
    ]

# Note [B3 matrix single-pass variant probes]: ``parse_variants`` and
# ``select_packages`` probed the canonical ``VARIANT_ORDER`` tuple
# linearly per chunk/package and rebuilt the ``{key: index}`` order
# map on every call; both are hoisted once. Probe order, dedup, and
# error strings are unchanged.
_VARIANT_ORDER_SET = frozenset(VARIANT_ORDER)
_VARIANT_ORDER_INDEX = {k: i for i, k in enumerate(VARIANT_ORDER)}

TOOL = "run_stackage_matrix.py"
TOOL_VERSION = "1.2"
SCHEMA = 1
ORACLE_KEY = "stock"

#: Prefix for per-program toolchain overrides. A variant whose probe
#: program is ``ghc-stable`` honours
#: ``RUN_STAMAGE_MATRIX_TOOLCHAIN_GHC_STABLE=/abs/path/to/ghc`` when that
#: variable names a non-blank value; otherwise the bare program name is
#: resolved via ``PATH`` as before. This is the general discovery hook
#: for site-local toolchains (ghcup layouts, Temurin JVM drivers) without
#: hardcoding host paths into ``VARIANT_TOOLCHAIN``.
TOOLCHAIN_ENV_PREFIX = "RUN_STAMAGE_MATRIX_TOOLCHAIN_"


def _env_name_for_prog(prog: str) -> str:
    return TOOLCHAIN_ENV_PREFIX + "".join(
        c.upper() if (c.isalnum() or c == "_") else "_" for c in prog
    )


def resolve_toolchain_prog(variant_key: str, prog: str) -> str:
    """Resolve one variant probe program to an executable path or name.

    A non-blank ``RUN_STAMAGE_MATRIX_TOOLCHAIN_<PROG>`` override wins;
    otherwise ``prog`` is returned unchanged for ``PATH`` lookup.
    Pure function (no filesystem probes), so slices stay deterministic.
    """
    _ = variant_key
    override = os.environ.get(_env_name_for_prog(prog), "")
    if override.strip():
        return override.strip()
    return prog


#: Cached short commit for compiler provenance (one git probe per run;
#: ``"unrecorded"`` only when git itself fails). Module-level so every
#: ``run_cell`` in the process reuses the same value deterministically.
_COMMIT_CACHE: dict[str, object] = {"done": False, "value": "unrecorded"}


def _repo_commit() -> str:
    """Current repo short HEAD, cached once per process (``INV-TEST-002``).

    Returns ``"unrecorded"`` only when ``git`` is unavailable or fails;
    never raises, so a cell can never die on provenance.
    """
    if _COMMIT_CACHE.get("done"):
        return str(_COMMIT_CACHE.get("value") or "unrecorded")
    try:
        proc = subprocess.run(
            ["git", "rev-parse", "--short", "HEAD"],
            cwd=str(REPO),
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            timeout=15,
        )
        out = proc.stdout.decode("utf-8", "replace").strip()
        _COMMIT_CACHE["value"] = out if proc.returncode == 0 and out else (
            "unrecorded"
        )
    except Exception:
        _COMMIT_CACHE["value"] = "unrecorded"
    _COMMIT_CACHE["done"] = True
    return str(_COMMIT_CACHE["value"])


def _resolve_compiler_bin(effective: str | None) -> str | None:
    """Resolve one effective compiler program to an absolute binary path.

    General-purpose (no per-variant special-casing): absolute or
    slash-bearing values resolve via ``os.path.realpath``; bare names
    resolve via ``shutil.which`` (then ``realpath``). Returns ``None``
    when nothing resolves, so unexecuted cells stay honestly ``None``
    (``INV-TEST-002``).
    """
    if not isinstance(effective, str) or not effective.strip():
        return None
    eff = effective.strip()
    if os.path.isabs(eff) or os.sep in eff:
        return os.path.realpath(eff)
    found = shutil.which(eff)
    if found:
        return os.path.realpath(found)
    return eff or None


def _provenance_version(cell: dict, effective_bin: str | None) -> str | None:
    """First line of ``[prog, --version``] for one executed cell.

    Reuses the already-probed ``cell["meta"]["ghc_version"]`` when it
    holds a real version line; otherwise probes the effective binary
    once (``--version``) so injected harnesses still record honest
    provenance. Returns ``None`` when no version line is available.
    """
    meta = cell.get("meta") if isinstance(cell.get("meta"), dict) else {}
    raw = meta.get("ghc_version") if isinstance(meta, dict) else None
    if isinstance(raw, str) and raw.strip() and not raw.startswith(
        "probe failed:"
    ):
        # Note [B3 matrix single-pass version line]: the cached version
        # blob was split twice (probe + index); one split feeds both.
        split_lines = raw.splitlines()
        first = split_lines[0].strip() if split_lines else ""
        if first:
            return first
    if effective_bin:
        try:
            rec = _telemetry.sample_build(
                [effective_bin, "--version"], timeout=60.0
            )
            blob = (
                str(rec.get("stdout", ""))
                + str(rec.get("stderr", ""))
            ).strip()
            if blob:
                first = blob.splitlines()[0].strip()
                if first:
                    return first
        except Exception:
            pass
    return None


def _attach_provenance(cell: dict, effective_bin: str | None) -> dict:
    """Stamp compiler provenance onto one actually-executed cell.

    Sets ``compiler_bin`` (resolved absolute path), ``compiler_version``
    (first ``--version`` line), ``commit`` (cached short HEAD), and
    ``host``. Call only on executed (``PASS``/``FAIL``) paths;
    unexecuted ``PENDING``/``UNRUN``/``MISSING_SDIST`` cells keep
    ``None`` (``INV-TEST-002``).
    """
    cell["compiler_bin"] = _resolve_compiler_bin(effective_bin)
    cell["compiler_version"] = _provenance_version(cell, effective_bin)
    comp_sha, rts_sha = compiler_rts_shas(effective_bin)
    cell["compiler_sha256"] = comp_sha
    cell["rts_sha256"] = rts_sha
    cell["commit"] = _repo_commit()
    try:
        cell["host"] = socket.gethostname()
    except Exception:
        cell["host"] = None
    return cell


def parse_variants(values: list[str] | None) -> list[str]:
    """Parse repeatable ``--variant`` filters; empty/None means all.

    Values must be canonical ``VARIANT_ORDER`` keys; anything else fails
    closed (``SystemExit``) so a typo never silently runs the full matrix.
    The result follows canonical ``VARIANT_ORDER`` order (deduplicated).
    """
    if not values:
        return list(VARIANT_ORDER)
    picked: list[str] = []
    seen: set[str] = set()
    for raw in values:
        for chunk in str(raw).split(","):
            chunk = chunk.strip()
            if not chunk:
                continue
            if chunk not in _VARIANT_ORDER_SET:
                raise SystemExit(
                    f"error: bad --variant {chunk!r}, want one of "
                    f"{', '.join(VARIANT_ORDER)}"
                )
            if chunk not in seen:
                seen.add(chunk)
                picked.append(chunk)
    if not picked:
        return list(VARIANT_ORDER)
    return sorted(picked, key=lambda k: _VARIANT_ORDER_INDEX[k])

#: Canonical 4-layer Stackage 9.14 differential smoke-test model
#: (Lane 92, single source of truth; imported by the dashboard renderers).
#: L0 is the 71-package core backbone; L1-L3 scale transparently to the
#: full ~3,500+ Stackage Nightly 9.14 snapshot.
STACKAGE_LAYERS: dict[str, dict[str, object]] = {
    "L0": {
        "label": "L0 · Core Backbone",
        "target_count": 71,
        "description": (
            "Boot-adjacent, containers/text/bytestring, parsers, "
            "async/STM, serialization, test frameworks "
            "(PR/daily smoke gate)"
        ),
    },
    "L1": {
        "label": "L1 · App Closure",
        "target_count": 300,
        "description": (
            "Transitive dependency closure of the 9 flagship apps + "
            "top-downloaded Hackage libs"
        ),
    },
    "L2": {
        "label": "L2 · Mid-Tier",
        "target_count": 1000,
        "description": (
            "Broad web, crypto, networking, database, math, and "
            "PureTH-heavy Stackage libraries"
        ),
    },
    "L3": {
        "label": "L3 · Full Stackage",
        "target_count": 3500,
        "description": (
            "Complete SHA-256-pinned Stackage Nightly 9.14 snapshot "
            "build + differential test-suite sweep"
        ),
    },
}
LAYER_ORDER: tuple[str, ...] = ("L0", "L1", "L2", "L3")

#: Differential test-suite verdicts vs the stock oracle (INV-TEST-002:
#: unexecuted cells stay PENDING/UNRUN, never fabricated MATCH).
DIFF_VS_STOCK_VALUES = ("MATCH", "DIVERGED", "ORACLE_FAIL", "PENDING", "UNRUN")

#: Variant toolchain probe program per canonical variant key. ``None``
#: means "no distinct driver; reuse the stock probe" (never invent one).
#: Every key of ``VARIANT_ORDER`` that should ever execute must appear
#: here; keys absent from this map (e.g. ``ghc-ng-wasmgc``,
#: ``ghc-ng-clr`` until their drivers land) never execute and stay
#: honestly ``PENDING`` (see Note [Unmapped-variant PENDING] in
#: :func:`run_cell`). Silently reusing the stock ``ghc`` probe for an
#: unmapped variant would misattribute stock telemetry to that variant
#: (``INV-TEST-002``).
VARIANT_TOOLCHAIN: dict[str, str | None] = {
    "stock": "ghc",
    "stock-stable-ghc": "ghc-stable",
    "ghc-ng-ncg": "ghc-ng",
    "ghc-ng-llvm": "ghc-ng-llvm",
    "temurin-jar": "ghc-temurin-jar",
    "temurin-ncg": "ghc-temurin",
    "temurin-llvm": "ghc-temurin-llvm",
    "graal-jar": "ghc-graal-jar",
}

#: Variants whose probe build emits JVM bytecode run under ``java -jar``.
JAR_VARIANTS = frozenset({"temurin-jar", "graal-jar"})

#: Native codegen backend exercised by each toolchain-mapped variant.
#: ``llvm`` variants must compile the probe with ``-fllvm`` so a passing
#: cell genuinely measures the LLVM path (``opt``/``llc``) instead of
#: silently re-measuring NCG (``INV-TEST-002``). Every key of
#: ``VARIANT_TOOLCHAIN`` must appear here; the module assert below fails
#: fast when a newly mapped variant forgets its backend.
VARIANT_BACKEND: dict[str, str] = {
    "stock": "ncg",
    "stock-stable-ghc": "ncg",
    "ghc-ng-ncg": "ncg",
    "ghc-ng-llvm": "llvm",
    "temurin-jar": "jar",
    "temurin-ncg": "ncg",
    "temurin-llvm": "llvm",
    "graal-jar": "jar",
}

assert set(VARIANT_BACKEND) == set(VARIANT_TOOLCHAIN), (
    "VARIANT_BACKEND must cover every VARIANT_TOOLCHAIN key: "
    f"{set(VARIANT_TOOLCHAIN) ^ set(VARIANT_BACKEND)}"
)

#: LLVM codegen helpers ``ghc -fllvm`` shells out to at probe-build time.
LLVM_TOOLS: tuple[str, ...] = ("opt", "llc")


def missing_llvm_tools() -> list[str]:
    """Names of absent ``ghc -fllvm`` helpers (pure PATH probe, no execution)."""
    return [tool for tool in LLVM_TOOLS if shutil.which(tool) is None]


# Note [w259 L0 real-matrix wave]: the full 71-package L0
# dependency-ordered wave (``--layer L0 --all-layer``) adds three
# fail-closed surfaces without changing existing selection, probe, or
# merge behavior: ``--epoch <sha256>`` pins the expected ``.pkg-cas``
# epoch (``INV-COMP-008``); offline ``cabal``/``ghc-pkg`` store
# resolution stays pure path/argv construction per host (never
# executed here); executed cells carry exact ``compiler_sha256`` /
# ``rts_sha256`` byte hashes. Partial or stale cached claims are
# refused (never merged, never overwritten).
W259_WANTED_VARIANTS = frozenset({"stock", "ghc-ng-ncg", "temurin-jar",
                                  "graal-jar"})

#: INV-COMP-008 epoch components for the matrix driver: the same pinned
#: source bytes as the live driver (compiler/RTS/codegen/CAS-schema),
#: so a matrix receipt epoch and a live-driver receipt epoch agree.
MATRIX_EPOCH_COMPONENTS: dict[str, list[str]] = {
    "compiler": ["scripts/compiler_variants.py"],
    "rts": ["scripts/run_stackage_conformance.py"],
    "codegen": ["scripts/run_stackage_matrix.py"],
    "cas-schema": ["scripts/ingest_stackage_results.py"],
}
MATRIX_EPOCH_DIGEST_LEN = 12

#: Pinned RTS manifest hashed into every executed cell's ``rts_sha256``.
RTS_PIN_REL = "scripts/run_stackage_conformance.py"

_EPOCH_CACHE: dict[str, object] = {"done": False, "root": "", "value": None}


def canonical_w259_variants() -> list[str]:
    """Canonical L0 real-matrix variants in ``VARIANT_ORDER`` order."""
    return [k for k in VARIANT_ORDER if k in W259_WANTED_VARIANTS]


def _component_digest(rel_paths: list[str], root: Path) -> str:
    """12-hex digest of pinned component file bytes (``INV-COMP-008``).

    An unreadable file contributes a stable ``absent:<rel>`` marker so
    the epoch stays deterministic while still changing when the file
    appears.
    """
    h = hashlib.sha256()
    for rel in sorted(rel_paths):
        try:
            blob = (Path(root) / rel).read_bytes()
        except OSError:
            blob = ("absent:" + rel).encode("utf-8")
        h.update(len(blob).to_bytes(8, "big"))
        h.update(blob)
    return h.hexdigest()[:MATRIX_EPOCH_DIGEST_LEN]


def compute_matrix_epoch(root: Path = REPO) -> dict[str, str]:
    """Current ``{component: 12-hex}`` ``.pkg-cas`` epoch.

    Pure function of the pinned compiler/RTS/codegen/CAS-schema source
    bytes; any drift changes the epoch so stale cached receipts
    deterministically miss instead of being served. The ``REPO``
    result is cached per process (same discipline as ``_COMMIT_CACHE``).
    """
    if _EPOCH_CACHE.get("done") and _EPOCH_CACHE.get("root") == str(root):
        cached = _EPOCH_CACHE.get("value")
        assert isinstance(cached, dict)
        return dict(cached)  # type: ignore[return-value]
    base = Path(root)
    epoch = {
        component: _component_digest(paths, base)
        for component, paths in MATRIX_EPOCH_COMPONENTS.items()
    }
    if str(root) == str(REPO):
        _EPOCH_CACHE["done"] = True
        _EPOCH_CACHE["root"] = str(root)
        _EPOCH_CACHE["value"] = dict(epoch)
    return epoch


def epoch_fingerprint(epoch: dict[str, str]) -> str:
    """Canonical short fingerprint string for one epoch mapping."""
    return "-".join("%s=%s" % (k, epoch[k]) for k in sorted(epoch))


def epoch_sha256(epoch: dict[str, str]) -> str:
    """Full SHA-256 pin over the canonical epoch fingerprint."""
    return hashlib.sha256(epoch_fingerprint(epoch).encode("utf-8")).hexdigest()


def parse_epoch(raw: str | None) -> str | None:
    """Validate ``--epoch``; ``None``/blank means unpinned.

    Returns the normalized 64-hex pin. Anything else raises
    ``ValueError`` (fail closed, never a guessed epoch).
    """
    if raw is None:
        return None
    text = str(raw).strip().lower()
    if not text:
        return None
    if len(text) != 64 or any(
            c not in "0123456789abcdef" for c in text):
        raise ValueError(
            "bad --epoch %r, want a 64-hex sha256 of the "
            "pkg-cas epoch fingerprint" % (raw,)
        )
    return text


def _sha256_file_bytes(path: Path) -> str | None:
    """Full SHA-256 of one file's bytes; ``None`` when unreadable."""
    try:
        digest = hashlib.sha256()
        with open(path, "rb") as fh:
            for chunk in iter(lambda: fh.read(65536), b""):
                digest.update(chunk)
        return digest.hexdigest()
    except OSError:
        return None


def compiler_rts_shas(
    effective_bin: str | None, root: Path = REPO
) -> tuple[str | None, str | None]:
    """Exact ``(compiler_sha256, rts_sha256)`` for one executed cell.

    ``compiler_sha256`` hashes the resolved toolchain binary bytes;
    ``rts_sha256`` hashes the pinned RTS manifest (``RTS_PIN_REL``).
    Either is ``None`` when the bytes are unavailable here (never
    fabricated, ``INV-TEST-002``).
    """
    compiler_sha: str | None = None
    resolved = _resolve_compiler_bin(effective_bin)
    if resolved is not None:
        cand = Path(resolved)
        if cand.is_file():
            compiler_sha = _sha256_file_bytes(cand)
    return (compiler_sha, _sha256_file_bytes(Path(root) / RTS_PIN_REL))


def attach_epoch(cell: dict, epoch: dict[str, str]) -> dict:
    """Stamp the ``.pkg-cas`` epoch onto one cell (executed or not)."""
    cell["pkg_cas_epoch"] = dict(epoch)
    cell["pkg_cas_epoch_fingerprint"] = epoch_fingerprint(epoch)
    cell["epoch_sha256"] = epoch_sha256(epoch)
    return cell


def cabal_store_dir(host: str | None) -> str:
    """Offline ``cabal`` store root for *host* (pure; env override wins).

    The Linux builder uses its scratch ``/build`` store; every other
    host keeps the historical ``~/.cabal/store`` default.
    """
    override = os.environ.get("CABAL_STORE_DIR", "").strip()
    if override:
        return override
    if is_linux_host(host):
        return "/build/cabal-store"
    return os.path.expanduser("~/.cabal/store")


def ghc_package_db(host: str | None) -> str:
    """Offline ``ghc-pkg`` package database for *host* (pure)."""
    override = os.environ.get("GHC_PACKAGE_DB", "").strip()
    if override:
        return override
    return cabal_store_dir(host) + "/package.db"


def cabal_offline_argv(host: str | None, *extra: str) -> list[str]:
    """``cabal --offline`` argv resolving the per-host store (pure).

    The ``cabal`` program itself resolves through the same per-host
    toolchain candidates as every other driver probe (NixOS profile
    paths on the Linux builder, ``PATH`` elsewhere); nothing is
    executed here.
    """
    cands = remote_toolchain_candidates(host, "cabal")
    cabal = cands[0] if cands else "cabal"
    return [cabal, "--offline", "--store-dir=" + cabal_store_dir(host),
            *extra]


def ghc_pkg_db_argv(host: str | None) -> list[str]:
    """``ghc-pkg list`` argv against the offline package db (pure)."""
    cands = remote_toolchain_candidates(host, "ghc-pkg")
    ghc_pkg = cands[0] if cands else "ghc-pkg"
    return [ghc_pkg, "list", "--package-db=" + ghc_package_db(host)]


def offline_store_status(host: str | None) -> dict[str, object]:
    """Resolved offline store surface for *host* (never executes).

    ``cabal_found``/``ghc_pkg_found`` are honest ``PATH`` probes for
    local reporting; on a remote host the target side resolves them
    when the driver runs there (never guessed here).
    """
    cabal_argv = cabal_offline_argv(host)
    ghc_pkg_argv = ghc_pkg_db_argv(host)
    return {
        "store_dir": cabal_store_dir(host),
        "package_db": ghc_package_db(host),
        "cabal_argv": cabal_argv,
        "ghc_pkg_argv": ghc_pkg_argv,
        "cabal_found": shutil.which(cabal_argv[0]) is not None,
        "ghc_pkg_found": shutil.which(ghc_pkg_argv[0]) is not None,
    }


def check_offline_store(host: str | None) -> list[str]:
    """Fail-closed shape gate for offline store resolution.

    Returns problems; ``[]`` means the store resolves. Tool absence
    is host-dependent and is reported by the caller as ``PENDING``,
    never a failure here (so ``--check`` stays green without a
    toolchain, exactly like the toolchain report).
    """
    try:
        store = cabal_store_dir(host)
        db = ghc_package_db(host)
        cabal_argv = cabal_offline_argv(host)
        ghc_pkg_argv = ghc_pkg_db_argv(host)
    except ValueError as exc:
        return ["bad offline-store host: %s" % (exc,)]
    problems: list[str] = []
    if not store.strip():
        problems.append("offline cabal store dir is empty")
    if not db.strip():
        problems.append("offline ghc-pkg package db is empty")
    if "--offline" not in cabal_argv:
        problems.append("cabal argv lost its --offline pin")
    if not any(a.startswith("--package-db=") for a in ghc_pkg_argv):
        problems.append("ghc-pkg argv lost its --package-db pin")
    if not any(a.startswith("--store-dir=") for a in cabal_argv):
        problems.append("cabal argv lost its --store-dir pin")
    return problems


def expected_cell_keys(
    packages: list[str], variants: list[str]
) -> set[str]:
    """Canonical ``(package, variant)`` cell keys for a full-wave claim."""
    return {"%s\0%s" % (name, variant)
            for name in packages for variant in variants}


def stale_partial_problems(
    doc: dict,
    *,
    expected_sha: str | None,
    expected_keys: set[str] | None = None,
    require_complete: bool = False,
) -> list[str]:
    """Fail-closed freshness/completeness gate for one cached receipt.

    ``[]`` means the cached doc may be merged: its ``epoch_sha256``
    matches the pinned epoch (when pinned) and — for a claimed-full
    wave (``require_complete``) — every expected cell key is present
    with a current-epoch stamp. Stale or partial claims are never
    served (``INV-COMP-008``).
    """
    problems: list[str] = []
    if expected_sha is not None:
        got = doc.get("epoch_sha256")
        if got != expected_sha:
            problems.append(
                "stale-pkg-cas-epoch: cached epoch_sha256 %r != "
                "expected %r; refusing to serve stale claims "
                "(re-emit at the current epoch)" % (got, expected_sha)
            )
    if require_complete:
        cells = doc.get("cells")
        if not isinstance(cells, dict):
            problems.append("partial-claim: receipt has no cells mapping")
            return problems
        if expected_keys is not None:
            missing = sorted(k for k in expected_keys if k not in cells)
            if missing:
                problems.append(
                    "partial-claim: %d expected cell(s) absent "
                    "(e.g. %s); refusing partial claims"
                    % (len(missing), ", ".join(missing[:3]))
                )
        if expected_sha is not None:
            stale = sorted(
                k for k, c in cells.items()
                if not isinstance(c, dict)
                or c.get("epoch_sha256") != expected_sha
            )
            if stale:
                problems.append(
                    "stale-pkg-cas-epoch: %d cell(s) with drifted or "
                    "missing epoch (e.g. %s); refusing stale claims"
                    % (len(stale), ", ".join(stale[:3]))
                )
    return problems

CELL_STATUSES = ("PASS", "FAIL", "BLOCKED", "MISSING_SDIST", "PENDING")


def _load_ingest_gate():
    """Import ``ingest_stackage_results`` (fail closed when unavailable)."""
    try:
        from scripts import ingest_stackage_results as ingest  # type: ignore[no-redef]
        return ingest
    except ImportError:
        pass
    try:
        import ingest_stackage_results as ingest  # type: ignore[no-redef]
        return ingest
    except ImportError as exc:
        raise ValueError(
            "ingest_stackage_results gate unavailable: %s" % (exc,))


def ingest_epoch_problems(
    doc: object, expected_epoch: dict[str, str] | None = None
) -> list[str]:
    """Exact ``INV-COMP-008`` epoch gate for one receipt (``[]`` = fresh).

    The document must carry ``pkg_cas_epoch`` exactly equal to the
    expected epoch (the current process epoch by default), the
    matching fingerprint, and the matching ``epoch_sha256`` pin; any
    cell carrying a non-``None`` epoch field must agree. Missing or
    drifted stamps are stale and never served.
    """
    want = dict(expected_epoch) if expected_epoch is not None \
        else compute_matrix_epoch()
    want_sha = epoch_sha256(want)
    if not isinstance(doc, dict):
        return ["stale-pkg-cas-epoch: receipt is not a JSON object"]
    problems: list[str] = []
    got_epoch = doc.get("pkg_cas_epoch")
    if not isinstance(got_epoch, dict) or got_epoch != want:
        problems.append(
            "stale-pkg-cas-epoch: receipt epoch %s != current %s; "
            "refusing to ingest stale receipts"
            % (got_epoch, epoch_fingerprint(want)))
    got_fp = doc.get("pkg_cas_epoch_fingerprint")
    if got_fp != epoch_fingerprint(want):
        problems.append(
            "stale-pkg-cas-epoch: receipt epoch fingerprint %r != %r"
            % (got_fp, epoch_fingerprint(want)))
    got_sha = doc.get("epoch_sha256")
    if got_sha != want_sha:
        problems.append(
            "stale-pkg-cas-epoch: receipt epoch_sha256 %r != %r"
            % (got_sha, want_sha))
    cells = doc.get("cells")
    if isinstance(cells, dict):
        for key in sorted(cells):
            cell = cells[key]
            if not isinstance(cell, dict):
                continue
            cell_epoch = cell.get("pkg_cas_epoch")
            if cell_epoch is not None and cell_epoch != want:
                problems.append(
                    "stale-pkg-cas-epoch: cell %r epoch != current epoch"
                    % (key,))
            cell_sha = cell.get("epoch_sha256")
            if cell_sha is not None and cell_sha != want_sha:
                problems.append(
                    "stale-pkg-cas-epoch: cell %r epoch_sha256 %r != %r"
                    % (key, cell_sha, want_sha))
    return problems


def verify_ingest_receipt(
    doc: dict,
    *,
    expected_host: str | None = None,
    expected_layer: str | None = None,
    expected_epoch: dict[str, str] | None = None,
) -> list[str]:
    """Epoch + real ingest gates over one receipt (``[]`` = admissible)."""
    problems = ingest_epoch_problems(doc, expected_epoch=expected_epoch)
    if problems:
        return problems
    ingest = _load_ingest_gate()
    return ingest.check_receipt(
        doc, expected_host=expected_host, expected_layer=expected_layer)


def ingest_docs_into_summary(
    docs: list[dict],
    target: str | Path,
    *,
    expected_host: str | None = None,
    expected_layer: str | None = None,
    expected_epoch: dict[str, str] | None = None,
    receipts: list[str] | None = None,
) -> dict:
    """Verify *docs* and merge them additively into the summary at *target*.

    Every receipt must pass :func:`verify_ingest_receipt` (exact epoch
    plus the real ``ingest_stackage_results`` gates) before anything
    is written; an existing target at a drifted epoch, a non-matrix
    target, or an unreadable target refuses with the file untouched.
    Returns the merged summary document (also written to *target*).
    """
    import copy as _copy

    want = dict(expected_epoch) if expected_epoch is not None \
        else compute_matrix_epoch()
    if not docs:
        raise ValueError("no receipts to ingest")
    refused: list[str] = []
    for i, doc in enumerate(docs):
        for problem in verify_ingest_receipt(
                doc, expected_host=expected_host,
                expected_layer=expected_layer, expected_epoch=want):
            refused.append("receipt #%d: %s" % (i, problem))
    if refused:
        raise ValueError(
            "refusing to ingest %d receipt problem(s): %s"
            % (len(refused), "; ".join(refused)))
    ingest = _load_ingest_gate()
    out = Path(target)
    existing: dict | None = None
    if out.is_file():
        try:
            existing = json.loads(out.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            raise ValueError(
                "existing --ingest-into %s is unreadable: %s; "
                "refusing to overwrite" % (out, exc))
        if not isinstance(existing, dict) or not isinstance(
                existing.get("cells"), dict):
            raise ValueError("existing summary has no cells mapping")
        # A target carrying epoch stamps must agree exactly; a legacy
        # unstamped target merges once and is stamped below.
        have_epoch = existing.get("pkg_cas_epoch")
        have_sha = existing.get("epoch_sha256")
        if have_epoch is not None and have_epoch != want:
            raise ValueError(
                "stale-pkg-cas-epoch: existing summary epoch %s != "
                "current %s; refusing to merge"
                % (have_epoch, epoch_fingerprint(want)))
        if have_sha is not None and have_sha != epoch_sha256(want):
            raise ValueError(
                "stale-pkg-cas-epoch: existing summary epoch_sha256 "
                "%r != %r; refusing to merge"
                % (have_sha, epoch_sha256(want)))
    merged = ingest.ingest_into_summary(
        _copy.deepcopy(docs), _copy.deepcopy(existing),
        receipts=list(receipts) if receipts is not None
        else ["run_stackage_matrix --ingest-into"],
        expected_host=expected_host, expected_layer=expected_layer)
    merged["pkg_cas_epoch"] = dict(want)
    merged["pkg_cas_epoch_fingerprint"] = epoch_fingerprint(want)
    merged["epoch_sha256"] = epoch_sha256(want)
    for cell in merged.get("cells", {}).values():
        if isinstance(cell, dict) and cell.get("pkg_cas_epoch") is None:
            attach_epoch(cell, want)
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(json.dumps(merged, indent=2, sort_keys=True) + "\n",
                   encoding="utf-8")
    return merged


def _esc_cmd(argv: list[str]) -> str:
    return " ".join(str(a) for a in argv)


def empty_telemetry() -> dict:
    """Honest zero record for a cell that never executed (no invention)."""
    return {
        "wall_seconds": None,
        "peak_rss_mb": None,
        "avg_cpu_pct": None,
        "peak_cpu_pct": None,
        "samples": [],
        "truncated": False,
    }


def _is_finite_nonneg(value: object) -> bool:
    return (
        isinstance(value, (int, float))
        and not isinstance(value, bool)
        and math.isfinite(float(value))
        and float(value) >= 0
    )


def layer_of(pkg: dict) -> str:
    """Layer tag for one package record; unlisted packages default to L0."""
    raw = pkg.get("layer")
    # Note [B3 matrix single-pass layer probe]: ``raw.strip()`` was
    # built twice per package (probe + return); one strip feeds both.
    if isinstance(raw, str):
        cleaned = raw.strip()
        if cleaned in STACKAGE_LAYERS:
            return cleaned
    return "L0"


def parse_layer(raw: str | None) -> str | None:
    """Parse ``--layer``; ``None``/``all`` means no filtering.

    Fail closed (``SystemExit``) on anything that is not a canonical
    layer name or ``all``.
    """
    if raw is None:
        return None
    name = raw.strip()
    if name.lower() == "all":
        return None
    if name not in STACKAGE_LAYERS:
        raise SystemExit(
            f"error: bad --layer {raw!r}, want one of "
            f"{', '.join(LAYER_ORDER)} or all"
        )
    return name


def load_smoke_set(repo: Path) -> list[dict]:
    """Load the 71-package smoke set; fail closed on malformed input."""
    path = repo / CONFORMANCE_REL
    try:
        doc = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        raise SystemExit(f"error: cannot load {CONFORMANCE_REL}: {exc}")
    pkgs = doc.get("packages")
    if not isinstance(pkgs, list) or not pkgs:
        raise SystemExit(f"error: {CONFORMANCE_REL} has no packages list")
    out = []
    for pkg in pkgs:
        if not isinstance(pkg, dict) or not isinstance(pkg.get("name"), str):
            continue
        out.append(
            {
                "name": str(pkg["name"]),
                "version": str(pkg.get("version", "unknown")),
                "profile": str(pkg.get("profile", "unknown")),
                "wave": pkg.get("wave", 0)
                if isinstance(pkg.get("wave"), int)
                else 0,
                "buildStatus": str(pkg.get("buildStatus", "unknown")),
                "layer": layer_of(pkg),
                "suites": [
                    s for s in pkg.get("suites", []) if isinstance(s, dict)
                ],
            }
        )
    out.sort(key=lambda p: (p["wave"], p["name"]))
    return out


def parse_waves(values: list[str] | None) -> set[int] | None:
    """Parse repeatable ``--wave`` filters: ``N``, ``A..B``, ``a,b``."""
    if not values:
        return None
    picked: set[int] = set()
    for raw in values:
        for chunk in str(raw).split(","):
            chunk = chunk.strip()
            if not chunk:
                continue
            if ".." in chunk:
                lo_s, _, hi_s = chunk.partition("..")
                try:
                    lo, hi = int(lo_s), int(hi_s)
                except ValueError:
                    raise SystemExit(f"error: bad --wave range {chunk!r}")
                if lo > hi:
                    lo, hi = hi, lo
                picked.update(range(lo, hi + 1))
            else:
                try:
                    picked.add(int(chunk))
                except ValueError:
                    raise SystemExit(f"error: bad --wave value {chunk!r}")
    return picked


def parse_shard(raw: str | None) -> tuple[int, int] | None:
    if not raw:
        return None
    try:
        k_s, _, n_s = raw.partition("/")
        k, n = int(k_s), int(n_s)
    except ValueError:
        raise SystemExit(f"error: bad --shard {raw!r}, want K/N")
    if n < 1 or k < 1 or k > n:
        raise SystemExit(f"error: bad --shard {raw!r}, need 1<=K<=N, N>=1")
    return (k, n)


def select_packages(
    smoke: list[dict],
    *,
    packages: str | None,
    waves: set[int] | None,
    shard: tuple[int, int] | None,
    layer: str | None = None,
) -> list[dict]:
    """Filter then deterministically shard (round-robin over wave order)."""
    # Note [B3 matrix single-pass selection]: the package/wave/layer
    # filters previously walked the candidate list once per active
    # filter (up to three passes); one walk applies every active
    # predicate, preserving validation order (unknown packages, then
    # bad layer) and selection order exactly.
    wanted: set[str] | None = None
    if packages:
        wanted = {p.strip() for p in packages.split(",") if p.strip()}
        unknown = sorted(wanted - {p["name"] for p in smoke})
        if unknown:
            raise SystemExit(f"error: unknown packages: {', '.join(unknown)}")
    if layer is not None and layer not in STACKAGE_LAYERS:
        raise SystemExit(
            f"error: bad layer {layer!r}, want one of "
            f"{', '.join(LAYER_ORDER)}"
        )
    selected = [
        p for p in smoke
        if (wanted is None or p["name"] in wanted)
        and (waves is None or p["wave"] in waves)
        and (layer is None or layer_of(p) == layer)
    ]
    selected.sort(key=lambda p: (p["wave"], p["name"]))
    if shard is not None:
        k, n = shard
        selected = [p for i, p in enumerate(selected) if i % n == k - 1]
    return selected


def _sha256_file(path: Path) -> tuple[int, str]:
    digest = hashlib.sha256()
    size = 0
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(65536), b""):
            digest.update(chunk)
            size += len(chunk)
    return (size, digest.hexdigest())


def _classify_artifact(name: str, executable: bool = False) -> str:
    lower = name.lower()
    if lower.endswith(".jar"):
        return ".jar"
    if lower.endswith(".a"):
        return ".a"
    if lower.endswith(".hi"):
        return ".hi"
    if lower.endswith(".o"):
        return ".o"
    if executable:
        return "native binary"
    return "file"


def collect_products(workdir: Path) -> tuple[list[dict], int]:
    """Stat every build product; missing files stay missing (never stubbed)."""
    products: list[dict] = []
    total = 0
    for path in sorted(workdir.rglob("*")):
        if not path.is_file() or path.name.startswith("."):
            continue
        try:
            size, sha = _sha256_file(path)
        except OSError:
            continue
        executable = bool(path.stat().st_mode & 0o111)
        kind = _classify_artifact(path.name, executable)
        if kind == "file" and not executable:
            continue
        if kind in ("native binary", ".jar") or path.suffix in (
            ".a",
            ".hi",
            ".o",
        ):
            products.append(
                {
                    "path": str(path.relative_to(workdir)),
                    "kind": kind,
                    "size_bytes": size,
                    "sha256": sha,
                }
            )
            total += size
    return (products, total)


def probe_kernel_source(name: str, version: str) -> tuple[str, str]:
    """Deterministic probe kernel + its expected stdout (oracle string)."""
    seed = int(hashlib.sha256(f"{name}-{version}".encode()).hexdigest()[:8], 16)
    src = (
        "module Main where\n"
        f"-- probe kernel for {name}-{version} (seed {seed})\n"
        "main :: IO ()\n"
        "main = putStrLn (\"probe:\" ++ show checksum)\n"
        "  where\n"
        f"    seed = {seed} :: Int\n"
        "    checksum = (seed * 1103515245 + 12345) `mod` 2147483648\n"
    )
    checksum = (seed * 1103515245 + 12345) % 2147483648
    return (src, f"probe:{checksum}\n")


def default_build_argv(
    variant_key: str, prog: str, workdir: Path, is_jar: bool
) -> tuple[list[str], list[str]]:
    """Default probe build/test commands for one variant toolchain.

    ``llvm``-backend variants compile with ``-fllvm`` so an executed cell
    genuinely exercises the LLVM path; every other native variant keeps
    the plain NCG ``-O1`` probe.
    """
    main_hs = str(workdir / "probe" / "Main.hs")
    if is_jar:
        jar = str(workdir / "probe.jar")
        return ([prog, "-o", jar, main_hs], ["java", "-jar", jar])
    exe = str(workdir / "probe-bin")
    extra = ["-fllvm"] if VARIANT_BACKEND.get(variant_key) == "llvm" else []
    return ([prog, "-O1", *extra, "-o", exe, main_hs], [exe])


def compile_telemetry_summary(cell: dict) -> dict:
    """Backwards-compatible compile-telemetry aliases (Lane 92).

    Derives ``compile_wall_s`` / ``compile_cpu_s`` / ``compile_peak_rss_mb``
    from the existing sampled ``telemetry`` block; unexecuted cells keep
    honest ``None`` values (INV-TEST-002: never fabricated).
    """
    tel = cell.get("telemetry") if isinstance(cell.get("telemetry"), dict) \
        else {}
    wall = tel.get("wall_seconds")
    rss = tel.get("peak_rss_mb")
    avg = tel.get("avg_cpu_pct")
    wall_f = wall if _is_finite_nonneg(wall) else None
    rss_f = rss if _is_finite_nonneg(rss) else None
    cpu_s: float | None = None
    if wall_f is not None and _is_finite_nonneg(avg):
        cpu_s = float(wall_f) * float(avg) / 100.0
    return {
        "compile_wall_s": wall_f,
        "compile_cpu_s": cpu_s,
        "compile_peak_rss_mb": rss_f,
    }


def _fresh_probe_suites(cell: dict) -> list[dict]:
    return [
        s for s in cell.get("suites", [])
        if isinstance(s, dict) and not s.get("legacy", False)
        and str(s.get("status", "")).upper() in ("PASS", "FAIL")
    ]


# Note [B3 matrix single-pass suite tally]: pass/fail counts and the
# differential stdout blob previously walked each suite list three
# times (two ``sum`` scans plus one join); one walk accumulates both
# counts and the stdout parts with identical totals and bytes.
def _suite_tally(suites: list[dict]) -> tuple[int, int, list[str]]:
    """(passed, failed, stdout parts) over fresh probe suites."""
    passed = 0
    failed = 0
    parts: list[str] = []
    for s in suites:
        status = str(s.get("status")).upper()
        if status == "PASS":
            passed += 1
        elif status == "FAIL":
            failed += 1
        else:
            continue
        parts.append(str(s.get("stdout", "")))
    return (passed, failed, parts)


def diff_vs_stock_for_cell(cell: dict, oracle_cell: dict | None) -> str:
    """Differential ``cabal test`` verdict for one cell vs stock oracle.

    ``MATCH``: both sides executed with identical pass/fail tallies and
    identical fresh-suite stdout hashes. ``DIVERGED``: both sides executed
    but pass tallies or stdout hashes differ (including a fixed oracle
    failure). ``ORACLE_FAIL``: the stock oracle side is missing or was
    never executed, so no comparison exists. ``PENDING``: this cell
    executed but suite comparison is not yet available. ``UNRUN``: this
    cell never executed (INV-TEST-002: never fabricate ``MATCH``).
    """
    if oracle_cell is None:
        return "ORACLE_FAIL"
    if cell.get("status") not in ("PASS", "FAIL"):
        return "UNRUN"
    if oracle_cell.get("status") not in ("PASS", "FAIL"):
        return "ORACLE_FAIL"
    mine = _fresh_probe_suites(cell)
    theirs = _fresh_probe_suites(oracle_cell)
    if not mine or not theirs:
        return "PENDING"
    my_pass, _my_fail, my_parts = _suite_tally(mine)
    or_pass, _or_fail, or_parts = _suite_tally(theirs)
    if (my_pass, len(mine)) != (or_pass, len(theirs)):
        return "DIVERGED"
    my_out = "".join(my_parts)
    or_out = "".join(or_parts)
    my_hash = hashlib.sha256(my_out.encode()).hexdigest()
    or_hash = hashlib.sha256(or_out.encode()).hexdigest()
    cell["test_suite_stdout_sha256"] = my_hash
    if my_hash != or_hash:
        return "DIVERGED"
    return "MATCH"


def annotate_diff_vs_stock(cells: dict[str, dict]) -> None:
    """Fill per-cell differential test-suite fields in place (Lane 92)."""
    by_pkg: dict[str, dict[str, dict]] = {}
    for key, cell in cells.items():
        if not isinstance(cell, dict):
            continue
        by_pkg.setdefault(str(cell.get("package", "")), {})[
            str(cell.get("variant", ""))] = cell
    for variants in by_pkg.values():
        oracle = variants.get(ORACLE_KEY)
        for variant, cell in variants.items():
            suites = _fresh_probe_suites(cell)
            passed, failed, parts = _suite_tally(suites)
            cell["test_suite_passed"] = passed
            cell["test_suite_failed"] = failed
            rc = suites[-1].get("exit_code") if suites else None
            cell["test_suite_rc"] = rc if isinstance(rc, int) else None
            if "test_suite_stdout_sha256" not in cell:
                if suites:
                    blob = "".join(parts)
                    cell["test_suite_stdout_sha256"] = hashlib.sha256(
                        blob.encode()).hexdigest()
                else:
                    cell["test_suite_stdout_sha256"] = None
            verdict = diff_vs_stock_for_cell(
                cell, oracle if variant != ORACLE_KEY else cell)
            if variant == ORACLE_KEY and cell.get("status") in ("PASS",
                                                                "FAIL"):
                verdict = "MATCH" if suites else "PENDING"
                if "test_suite_stdout_sha256" not in cell:
                    cell["test_suite_stdout_sha256"] = None
            cell["diff_vs_stock"] = verdict
            cell.update({k: v for k, v in compile_telemetry_summary(cell).items()
                         if k not in cell})


def _stamp_cell_lane92(cell: dict) -> dict:
    """Fill Lane-92 cell fields for a single-cell context (no oracle).

    Executed cells (PASS/FAIL) get honest compile aliases and suite
    tallies with a ``PENDING`` differential placeholder; the shard-level
    :func:`annotate_diff_vs_stock` refines the verdict once the stock
    oracle cell is known. Unexecuted cells stay ``UNRUN`` (INV-TEST-002).
    """
    if not str(cell.get("layer", "")) in STACKAGE_LAYERS:
        cell["layer"] = "L0"
    # Backfill for pre-epoch records (Lane 92 compatible): missing
    # epoch/SHA fields stay honestly ``None`` (never backfilled blind).
    for _key in ("pkg_cas_epoch", "pkg_cas_epoch_fingerprint",
                 "epoch_sha256", "compiler_sha256", "rts_sha256"):
        if _key not in cell:
            cell[_key] = None
    for key, value in compile_telemetry_summary(cell).items():
        if cell.get(key) is None:
            cell[key] = value
    suites = _fresh_probe_suites(cell)
    cell["test_suite_passed"] = sum(
        1 for s in suites if str(s.get("status")).upper() == "PASS")
    cell["test_suite_failed"] = sum(
        1 for s in suites if str(s.get("status")).upper() == "FAIL")
    if cell.get("test_suite_rc") is None:
        rc = suites[-1].get("exit_code") if suites else None
        cell["test_suite_rc"] = rc if isinstance(rc, int) else None
    if cell.get("test_suite_stdout_sha256") is None and suites:
        blob = "".join(str(s.get("stdout", "")) for s in suites)
        cell["test_suite_stdout_sha256"] = hashlib.sha256(
            blob.encode()).hexdigest()
    if cell.get("diff_vs_stock") not in DIFF_VS_STOCK_VALUES:
        cell["diff_vs_stock"] = "UNRUN"
    if cell.get("status") in ("PASS", "FAIL"):
        if cell.get("diff_vs_stock") == "UNRUN":
            cell["diff_vs_stock"] = "PENDING"
    else:
        cell["diff_vs_stock"] = "UNRUN"
    return cell


def run_cell(
    pkg: dict,
    variant_key: str,
    *,
    timeout: float,
    scratch_parent: str | None = None,
    build_argv: list[str] | None = None,
    test_argv: list[str] | None = None,
    expected_stdout: str | None = None,
    epoch: dict[str, str] | None = None,
) -> dict:
    """Execute one ``(package, variant)`` cell; never invent telemetry.

    ``build_argv``/``test_argv`` inject an explicit real command (used by
    tests on hosts without a Haskell toolchain); the default path probes
    the variant toolchain and compiles the per-package probe kernel.
    ``epoch`` pins the ``.pkg-cas`` epoch stamped onto the cell
    (``None`` means the current process epoch). Timeouts kill the whole
    process group (no orphans).
    """
    name, version = pkg["name"], pkg["version"]
    key = f"{name}\0{variant_key}"
    injected = build_argv is not None
    cell = {
        "package": name,
        "version": version,
        "variant": variant_key,
        "wave": pkg.get("wave", 0),
        "profile": pkg.get("profile", "unknown"),
        "layer": layer_of(pkg),
        "status": "PENDING",
        "exit_code": None,
        "timed_out": False,
        "build": {
            "command": [],
            "exit_code": None,
            "timed_out": False,
            "stdout": "",
            "stderr": "",
        },
        "suites": [],
        "telemetry": empty_telemetry(),
        "test_telemetry": empty_telemetry(),
        "compile_wall_s": None,
        "compile_cpu_s": None,
        "compile_peak_rss_mb": None,
        "test_suite_rc": None,
        "test_suite_passed": 0,
        "test_suite_failed": 0,
        "test_suite_stdout_sha256": None,
        "diff_vs_stock": "UNRUN",
        "compiler_bin": None,
        "compiler_version": None,
        "compiler_sha256": None,
        "rts_sha256": None,
        "pkg_cas_epoch": None,
        "pkg_cas_epoch_fingerprint": None,
        "epoch_sha256": None,
        "commit": None,
        "host": None,
        "products": [],
        "artifact_bytes": 0,
        "meta": {
            "modules": None,
            "ghc_version": None,
            "flags": ["-O1"],
            "deps": None,
            "profile": pkg.get("profile", "unknown"),
            "wave": pkg.get("wave", 0),
        },
        "note": "",
    }
    legacy_suites = [
        {
            "name": str(s.get("suite", s.get("name", "unknown"))),
            "origin": str(s.get("origin", "upstream")),
            "legacy": True,
            "status": "LEGACY",
            "exit_code": None,
            "wall_seconds": None,
            "stdout": "",
            "stderr": "",
            "verdict_vs_stock": "LEGACY",
            "detail": str(s.get("verdict", s.get("detail", ""))),
        }
        for s in pkg.get("suites", [])
    ]
    cell["suites"] = list(legacy_suites)
    attach_epoch(cell, dict(epoch) if epoch is not None
                 else compute_matrix_epoch())

    # Note [Unmapped-variant PENDING]: a variant key with no entry in
    # ``VARIANT_TOOLCHAIN`` has no known driver on any host, so the cell
    # was never executed here and stays honestly ``PENDING`` (never
    # ``BLOCKED``). In particular this must NOT fall back to the stock
    # ``ghc`` probe: that would misattribute stock telemetry to the
    # unmapped variant (INV-TEST-002). An explicit ``None`` entry keeps
    # the documented "reuse the stock probe" meaning.
    if variant_key not in VARIANT_TOOLCHAIN:
        cell["status"] = "PENDING"
        cell["note"] = (
            f"variant {variant_key!r} has no toolchain mapping in "
            "VARIANT_TOOLCHAIN; no driver attempted here yet."
        )
        cell["build"] = {
            "command": [],
            "exit_code": None,
            "timed_out": False,
            "stdout": "",
            "stderr": f"no toolchain mapping for variant {variant_key!r}",
        }
        return _stamp_cell_lane92(cell)
    prog = VARIANT_TOOLCHAIN[variant_key]
    if prog is None:
        prog = "ghc"
    prog = resolve_toolchain_prog(variant_key, prog)
    if not injected:
        if str(pkg.get("buildStatus", "")).startswith("missing-sdist"):
            pv = f"{pkg.get('name', '')}-{pkg.get('version', '')}"
            nix_snap = (
                Path(__file__).resolve().parents[1]
                / "nix" / "stackage-914-snapshot.nix"
            )
            pinned = False
            try:
                if nix_snap.is_file():
                    pinned = f'"{pv}" = fetchurl' in nix_snap.read_text(
                        encoding="utf-8"
                    )
            except OSError:
                pinned = False
            if not pinned:
                cell["status"] = "MISSING_SDIST"
                cell["note"] = (
                    "legacy campaign reports missing-sdist and no SHA-256 "
                    "pin exists in nix/stackage-914-snapshot.nix."
                )
                return _stamp_cell_lane92(cell)
        if shutil.which(prog) is None:
            # Note [Missing-toolchain PENDING]: a variant whose
            # Haskell toolchain is absent on this host was never
            # executed here, so the cell stays honestly ``PENDING``
            # (never ``BLOCKED``).  ``BLOCKED`` is reserved for
            # actual package-level blockers encountered during
            # execution; ``MISSING_SDIST`` stays for genuinely
            # missing sdists above.  Genuine build/test failures
            # still classify as ``FAIL`` below.
            cell["status"] = "PENDING"
            cell["note"] = (
                f"toolchain {prog!r} unavailable on this host "
                "(not found on PATH); package not attempted here yet."
            )
            cell["build"] = {
                "command": [prog, "--version"],
                "exit_code": 127,
                "timed_out": False,
                "stdout": "",
                "stderr": f"{prog}: command not found",
            }
            return _stamp_cell_lane92(cell)
        if not injected and VARIANT_BACKEND.get(variant_key) == "llvm":
            # Note [Missing-LLVM-tools PENDING]: ``ghc -fllvm`` shells
            # out to ``opt``/``llc`` at build time. When the driver is
            # present but its backend helpers are absent from ``PATH``,
            # the declared LLVM path can never execute here, so the cell
            # stays honestly ``PENDING`` (never a bogus NCG-measured
            # ``FAIL`` against the LLVM column) with empty samples.
            missing = missing_llvm_tools()
            if missing:
                cell["status"] = "PENDING"
                cell["note"] = (
                    f"llvm backend tools missing from PATH: "
                    f"{', '.join(missing)} "
                    f"({prog} -fllvm requires opt+llc); "
                    "package not attempted here yet."
                )
                cell["build"] = {
                    "command": [prog, "-fllvm", "--version"],
                    "exit_code": 127,
                    "timed_out": False,
                    "stdout": "",
                    "stderr": f"llvm backend tools missing: "
                    f"{', '.join(missing)}",
                }
                return _stamp_cell_lane92(cell)

    workdir = Path(
        tempfile.mkdtemp(
            prefix=f"stackage-{name}-{variant_key}-", dir=scratch_parent
        )
    )
    try:
        if injected:
            build_cmd = list(build_argv or [])
            test_cmd = list(test_argv) if test_argv else []
        else:
            probe_dir = workdir / "probe"
            probe_dir.mkdir(parents=True, exist_ok=True)
            src, expected = probe_kernel_source(name, version)
            (probe_dir / "Main.hs").write_text(src, encoding="utf-8")
            expected_stdout = expected
            is_jar = variant_key in JAR_VARIANTS
            build_cmd, test_cmd = default_build_argv(
                variant_key, prog, workdir, is_jar
            )
            if VARIANT_BACKEND.get(variant_key) == "llvm":
                cell["meta"]["flags"] = ["-O1", "-fllvm"]
            cell["meta"]["modules"] = 1
            try:
                ver = _telemetry.sample_build(
                    [prog, "--version"], timeout=min(timeout, 60.0)
                )
                out = (ver.get("stdout", "") + ver.get("stderr", "")).strip()
                cell["meta"]["ghc_version"] = out.splitlines()[0] if out else ""
            except Exception as exc:  # fail closed, never crash the shard
                cell["meta"]["ghc_version"] = f"probe failed: {exc}"

        build_rec = _telemetry.sample_build(
            build_cmd, cwd=str(workdir), timeout=timeout
        )
        build_telemetry = {
            "wall_seconds": build_rec["wall_seconds"],
            "peak_rss_mb": build_rec["peak_rss_mb"],
            "avg_cpu_pct": build_rec["avg_cpu_pct"],
            "peak_cpu_pct": build_rec["peak_cpu_pct"],
            "samples": build_rec["samples"],
            "truncated": build_rec["truncated"],
        }
        cell["telemetry"] = build_telemetry
        cell["build"] = {
            "command": build_rec["command"],
            "exit_code": build_rec["exit_code"],
            "timed_out": build_rec["timed_out"],
            "stdout": build_rec["stdout"][-8000:],
            "stderr": build_rec["stderr"][-8000:],
        }
        cell["exit_code"] = build_rec["exit_code"]
        cell["timed_out"] = bool(build_rec["timed_out"])
        if build_rec["timed_out"] or (build_rec["exit_code"] or 0) != 0:
            cell["status"] = "FAIL"
            cell["note"] = (
                "probe-kernel build failed or timed out; "
                "see build log (whole process group reaped)."
                if not injected
                else "injected build command failed or timed out; "
                "see build log (whole process group reaped)."
            )
            _attach_provenance(
                cell,
                (build_rec["command"][0] if build_rec.get("command")
                 else (build_cmd[0] if build_cmd else prog)),
            )
            return _stamp_cell_lane92(cell)

        products, total = collect_products(workdir)
        cell["products"] = products
        cell["artifact_bytes"] = total

        if not test_cmd:
            cell["status"] = "PASS"
            cell["note"] = "build passed; no test command recorded."
            _attach_provenance(
                cell,
                (build_rec["command"][0] if build_rec.get("command")
                 else (build_cmd[0] if build_cmd else prog)),
            )
            return _stamp_cell_lane92(cell)
        test_rec = _telemetry.sample_build(
            test_cmd, cwd=str(workdir), timeout=timeout
        )
        cell["test_telemetry"] = {
            "wall_seconds": test_rec["wall_seconds"],
            "peak_rss_mb": test_rec["peak_rss_mb"],
            "avg_cpu_pct": test_rec["avg_cpu_pct"],
            "peak_cpu_pct": test_rec["peak_cpu_pct"],
            "samples": test_rec["samples"],
            "truncated": test_rec["truncated"],
        }
        suite_ok = (test_rec["exit_code"] or 0) == 0 and not test_rec[
            "timed_out"
        ]
        if expected_stdout is not None:
            suite_ok = suite_ok and test_rec["stdout"] == expected_stdout
        cell["suites"] = legacy_suites + [
            {
                "name": "matrix-probe",
                "origin": "driver",
                "legacy": False,
                "status": "PASS" if suite_ok else "FAIL",
                "exit_code": test_rec["exit_code"],
                "wall_seconds": test_rec["wall_seconds"],
                "stdout": test_rec["stdout"][-8000:],
                "stderr": test_rec["stderr"][-8000:],
                "verdict_vs_stock": "ORACLE_SELF"
                if variant_key == ORACLE_KEY
                else "PENDING_STOCK_COMPARE",
                "detail": "fresh matrix-probe run in this shard",
            }
        ]
        cell["exit_code"] = test_rec["exit_code"]
        cell["timed_out"] = bool(test_rec["timed_out"])
        cell["status"] = "PASS" if suite_ok else "FAIL"
        cell["note"] = (
            "fresh probe-kernel build+run in this shard; "
            "legacy campaign suites are marked LEGACY, not re-run."
            if not injected
            else "injected build+test commands executed in this shard."
        )
        _attach_provenance(
            cell,
            (build_rec["command"][0] if build_rec.get("command")
             else (build_cmd[0] if build_cmd else prog)),
        )
        return _stamp_cell_lane92(cell)
    finally:
        shutil.rmtree(workdir, ignore_errors=True)


def _cell_sort_key(item: tuple[str, dict]) -> tuple[str, str]:
    pkg, variant = item[0].split("\0")
    order = {k: i for i, k in enumerate(VARIANT_ORDER)}
    return (pkg, f"{order.get(variant, 99):02d}")


def run_shard(
    selected: list[dict],
    variants: list[str],
    *,
    timeout: float,
    jobs: int,
    shard_label: str | None,
    scratch_parent: str | None = None,
    epoch: dict[str, str] | None = None,
) -> dict:
    """Execute every ``(package, variant)`` cell with bounded concurrency.

    ``epoch`` pins the ``.pkg-cas`` epoch stamped onto every cell and
    the shard doc (``None`` means the current process epoch).
    """
    cells: dict[str, dict] = {}
    active_epoch = dict(epoch) if epoch is not None else compute_matrix_epoch()
    started = time.monotonic()
    with concurrent.futures.ThreadPoolExecutor(max_workers=max(jobs, 1)) as ex:
        future_to_key = {}
        for pkg in selected:
            for variant in variants:
                fut = ex.submit(
                    run_cell,
                    pkg,
                    variant,
                    timeout=timeout,
                    scratch_parent=scratch_parent,
                    epoch=active_epoch,
                )
                future_to_key[fut] = f"{pkg['name']}\0{variant}"
        for fut in concurrent.futures.as_completed(future_to_key):
            key = future_to_key[fut]
            try:
                cells[key] = fut.result()
            except Exception as exc:  # a cell must never kill its shard
                pkg_name, variant = key.split("\0")
                cells[key] = _stamp_cell_lane92({
                    "package": pkg_name,
                    "variant": variant,
                    "layer": "L0",
                    "status": "FAIL",
                    "exit_code": None,
                    "timed_out": False,
                    "build": {
                        "command": [],
                        "exit_code": None,
                        "timed_out": False,
                        "stdout": "",
                        "stderr": f"runner-internal error: {exc}",
                    },
                    "suites": [],
                    "telemetry": empty_telemetry(),
                    "test_telemetry": empty_telemetry(),
                    "test_suite_rc": None,
                    "test_suite_passed": 0,
                    "test_suite_failed": 0,
                    "test_suite_stdout_sha256": None,
                    "diff_vs_stock": "PENDING",
                    "compiler_bin": None,
                    "compiler_version": None,
                    "compiler_sha256": None,
                    "rts_sha256": None,
                    "pkg_cas_epoch": None,
                    "pkg_cas_epoch_fingerprint": None,
                    "epoch_sha256": None,
                    "commit": None,
                    "host": None,
                    "compile_wall_s": None,
                    "compile_cpu_s": None,
                    "compile_peak_rss_mb": None,
                    "products": [],
                    "artifact_bytes": 0,
                    "meta": {},
                    "note": f"runner-internal error: {exc}",
                })
    annotate_diff_vs_stock(cells)
    ordered = {k: cells[k] for k, _ in sorted(cells.items(), key=_cell_sort_key)}
    counts: dict[str, int] = {s: 0 for s in CELL_STATUSES}
    for cell in ordered.values():
        # Note [B3 matrix single-pass merge tally]: the status was
        # fetched twice per cell (probe + increment); one fetch feeds
        # both with an identical summary.
        status = cell.get("status", "PENDING")
        counts[status] = counts.get(status, 0) + 1
    return {
        "schema": SCHEMA,
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "shard": shard_label,
        "packages": sorted({p["name"] for p in selected}),
        "variants": list(variants),
        "pkg_cas_epoch": dict(active_epoch),
        "pkg_cas_epoch_fingerprint": epoch_fingerprint(active_epoch),
        "epoch_sha256": epoch_sha256(active_epoch),
        "cells": ordered,
        "summary": {
            "cells_total": len(ordered),
            "status_counts": counts,
            "elapsed_seconds": round(time.monotonic() - started, 3),
        },
    }


def _executed_rank(status: str) -> int:
    return {"PASS": 4, "FAIL": 3, "BLOCKED": 2, "MISSING_SDIST": 1}.get(status, 0)


def merge_shards(docs: list[dict]) -> tuple[dict[str, dict], dict]:
    """Additive deterministic merge keyed by ``(package, variant)``.

    Shards are disjoint by construction; on a true conflict the executed
    record outranks PENDING (PASS > FAIL > BLOCKED > MISSING_SDIST >
    PENDING), ties broken deterministically (record kept as-is).
    """
    merged: dict[str, dict] = {}
    conflicts = 0
    for doc in docs:
        cells = doc.get("cells", {})
        if not isinstance(cells, dict):
            continue
        for key in sorted(cells):
            cell = cells[key]
            if not isinstance(cell, dict):
                continue
            if key not in merged:
                merged[key] = cell
            elif merged[key] != cell:
                conflicts += 1
                old_rank = _executed_rank(str(merged[key].get("status")))
                new_rank = _executed_rank(str(cell.get("status")))
                if new_rank > old_rank:
                    merged[key] = cell
    for cell in merged.values():
        # Backfill Lane-92 fields onto pre-lane records (backwards
        # compatible: existing telemetry/suites are preserved as-is).
        _stamp_cell_lane92(cell)
    annotate_diff_vs_stock(merged)
    ordered = {k: merged[k] for k, _ in sorted(merged.items(), key=_cell_sort_key)}
    counts: dict[str, int] = {s: 0 for s in CELL_STATUSES}
    for cell in ordered.values():
        # Note [B3 matrix single-pass merge tally]: the status was
        # fetched twice per cell (probe + increment); one fetch feeds
        # both with an identical summary.
        status = cell.get("status", "PENDING")
        counts[status] = counts.get(status, 0) + 1
    summary = {
        "cells_total": len(ordered),
        "status_counts": counts,
        "conflicts_resolved": conflicts,
    }
    return ordered, summary


def merge_slice_into_existing(
    existing: dict, new_doc: dict, shard_label: str | None
) -> dict:
    """Merge one freshly executed slice doc into a prior matrix doc.

    Additive and deterministic: pre-existing executed cells survive when
    the new slice carries only ``PENDING`` for them (executed-rank wins
    via :func:`merge_shards`); genuinely re-executed cells replace stale
    ones. ``ValueError`` when ``existing`` is not a matrix doc (fail
    closed: the caller must refuse to overwrite, never clobber).
    """
    if not isinstance(existing, dict) or not isinstance(
            existing.get("cells"), dict):
        raise ValueError("existing doc has no cells mapping")
    if not isinstance(new_doc, dict) or not isinstance(
            new_doc.get("cells"), dict):
        raise ValueError("new slice doc has no cells mapping")
    cells, summary = merge_shards([existing, new_doc])
    order = {k: i for i, k in enumerate(VARIANT_ORDER)}
    merged_variants = sorted(
        {str(c.get("variant")) for c in cells.values()
         if str(c.get("variant")) in order},
        key=lambda k: order[k],
    )
    # Epoch provenance follows the fresh slice (fail closed: a merged
    # doc never silently keeps a drifted epoch; callers pinning
    # ``--epoch`` re-verify via :func:`stale_partial_problems`).
    merged_epoch = new_doc.get("pkg_cas_epoch")
    if not isinstance(merged_epoch, dict):
        merged_epoch = existing.get("pkg_cas_epoch")
    if not isinstance(merged_epoch, dict):
        merged_epoch = compute_matrix_epoch()
    return {
        "schema": SCHEMA,
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "shard": f"merged+{shard_label}" if shard_label else "merged",
        "packages": sorted({k.split("\0")[0] for k in cells}),
        "variants": merged_variants,
        "pkg_cas_epoch": dict(merged_epoch),
        "pkg_cas_epoch_fingerprint": epoch_fingerprint(merged_epoch),
        "epoch_sha256": epoch_sha256(merged_epoch),
        "cells": cells,
        "summary": summary,
    }


def check_matrix_selection(
    smoke: list[dict],
    selected: list[dict],
    variants: list[str],
    layer: str | None,
) -> list[str]:
    """Fail-closed preflight for the L0/L1 differential smoke gate.

    Validates everything ``--check`` can decide without executing a
    cell: the smoke set is non-empty with canonical layer tags, the
    toolchain/backend registries cover exactly the canonical variant
    keys, and every selected package's probe kernel round-trips its
    seeded checksum (``INV-TEST-004``: the exact bytes whose stdout
    hash the differential comparison consumes). Returns a list of
    problem strings; ``[]`` means the gate passes. Toolchain presence
    is reported by the caller, never a failure (host-dependent).
    """
    problems: list[str] = []
    if not smoke:
        problems.append("smoke set is empty")
    for pkg in smoke:
        if layer_of(pkg) not in STACKAGE_LAYERS:
            problems.append(
                f"package {pkg.get('name')!r} has non-canonical layer "
                f"{pkg.get('layer')!r}"
            )
    if set(VARIANT_TOOLCHAIN) - set(VARIANT_ORDER):
        problems.append(
            "VARIANT_TOOLCHAIN keys outside VARIANT_ORDER: "
            f"{sorted(set(VARIANT_TOOLCHAIN) - set(VARIANT_ORDER))}"
        )
    if set(VARIANT_BACKEND) != set(VARIANT_TOOLCHAIN):
        problems.append(
            "VARIANT_BACKEND must cover exactly VARIANT_TOOLCHAIN keys: "
            f"{sorted(set(VARIANT_TOOLCHAIN) ^ set(VARIANT_BACKEND))}"
        )
    if not set(JAR_VARIANTS) <= set(VARIANT_TOOLCHAIN):
        problems.append(
            "JAR_VARIANTS outside VARIANT_TOOLCHAIN: "
            f"{sorted(set(JAR_VARIANTS) - set(VARIANT_TOOLCHAIN))}"
        )
    for key in variants:
        if key not in _VARIANT_ORDER_SET:
            problems.append(f"selected variant {key!r} is not canonical")
    for pkg in selected:
        name, version = pkg["name"], pkg["version"]
        src, expected = probe_kernel_source(name, version)
        seed = int(
            hashlib.sha256(f"{name}-{version}".encode()).hexdigest()[:8], 16
        )
        want = f"probe:{(seed * 1103515245 + 12345) % 2147483648}\n"
        if expected != want or str(seed) not in src:
            problems.append(
                f"probe-kernel digest fidelity drift for {name}-{version}"
            )
    if layer is not None and layer not in STACKAGE_LAYERS:
        problems.append(f"layer {layer!r} is not canonical")
    return problems


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(
        description="Stackage 9.14 matrix runner (variants from VARIANT_ORDER)"
    )
    ap.add_argument("--wave", action="append", default=[],
                    help="wave filter, repeatable; N, A..B, or a,b")
    ap.add_argument("--packages", default=None,
                    help="comma-separated package subset")
    ap.add_argument("--all", action="store_true",
                    help="run all smoke-set packages")
    ap.add_argument("--all-layer", action="store_true",
                    help="run every package of the selected --layer in "
                    "dependency (wave) order; needs an explicit --layer "
                    "L0..L3 and is mutually exclusive with --packages")
    ap.add_argument("--epoch", default=None,
                    help="pinned 64-hex sha256 of the expected .pkg-cas "
                    "epoch fingerprint (INV-COMP-008); a drifted epoch or "
                    "a stale/partial cached --out is refused fail-closed")
    ap.add_argument("--shard", default=None, help="K/N shard slice")
    ap.add_argument("--jobs", type=int, default=4)
    ap.add_argument("--timeout", type=float, default=600.0)
    ap.add_argument("--out", default=str(DEFAULT_OUT_REL))
    ap.add_argument("--ingest-into", default=None,
                    help="also ingest this run's verified receipt into "
                    "the Stackage summary at this path (schema of "
                    "docs/reports/stackage-matrix-runs.json) after the "
                    "exact INV-COMP-008 epoch + ingest gates; the "
                    "summary is untouched when verification refuses. "
                    "Execution/merge modes only (never --dry-run/--check)")
    ap.add_argument("--sdist-dir", default=None,
                    help="reserved: staged sdist directory probe")
    ap.add_argument("--merge-shards", nargs="+", default=None,
                    help="glob(s) or paths of shard JSONs to merge")
    ap.add_argument("--dry-run", action="store_true")
    ap.add_argument("--check", action="store_true",
                    help="preflight gate: validate the smoke set, variant "
                    "registry, layer tags, and probe-kernel digest fidelity "
                    "without executing any cell")
    ap.add_argument("--list-packages", action="store_true")
    ap.add_argument("--layer", default="all",
                    help="layer filter: L0, L1, L2, L3, or all (default: all)")
    ap.add_argument("--variant", action="append", default=[],
                    help="variant slice, repeatable; one canonical "
                    "VARIANT_ORDER key or a,b (default: all variants). "
                    "Results merge additively into --out so existing "
                    "executed cells are never overwritten.")
    ap.add_argument("--remote-host", default=None,
                    help="campaign host for the L0 run: "
                    "x86_64-linux-9 (or linux-9) for the Linux L0 "
                    "campaign, aarch64-darwin-{3,4,5}.lan for Darwin "
                    "(default: local execution). Selection modes "
                    "(--dry-run/--list-packages/--check) resolve "
                    "Linux store/compiler paths without executing; "
                    "execution on a mismatched host fails closed with "
                    "the exact remote_ssh.sh command to run instead.")
    args = ap.parse_args(argv)

    repo = REPO
    try:
        variants = parse_variants(args.variant or None)
    except SystemExit as exc:
        print(str(exc), file=sys.stderr)
        return 2
    layer = parse_layer(args.layer)
    try:
        remote_host = normalize_remote_host(args.remote_host)
    except ValueError as exc:
        print("error: %s" % exc, file=sys.stderr)
        return 2
    try:
        expected_sha = parse_epoch(args.epoch)
    except ValueError as exc:
        print("error: %s" % exc, file=sys.stderr)
        return 2
    remote_arch = host_os_arch(remote_host)

    if args.ingest_into is not None and (
            args.check or args.dry_run or args.list_packages):
        print("error: --ingest-into needs an execution or --merge-shards "
              "run, not --check/--dry-run/--list-packages; refusing",
              file=sys.stderr)
        return 2

    if args.check:
        # Preflight gate: no cell executes here. With no selector flags
        # the whole smoke set is checked; otherwise the selected slice.
        smoke = load_smoke_set(repo)
        waves = parse_waves(args.wave or None)
        shard = parse_shard(args.shard)
        selected = select_packages(smoke, packages=args.packages,
                                   waves=waves, shard=shard, layer=layer)
        problems = check_matrix_selection(smoke, selected, variants, layer)
        present = []
        missing = []
        for key in variants:
            prog = VARIANT_TOOLCHAIN.get(key)
            eff = resolve_toolchain_prog(
                key, prog if prog is not None else "ghc") if prog else None
            if eff is not None and shutil.which(eff) is not None:
                present.append(f"{key}={eff}")
            else:
                missing.append(key)
        shard_label = f"shard {args.shard}" if args.shard else "unsharded"
        layer_label = f"layer {layer}" if layer else "all layers"
        print(f"check: {len(selected)} packages x {len(variants)} variants "
              f"= {len(selected) * len(variants)} cells "
              f"({shard_label}, {layer_label})")
        print(f"check: probe-kernel digest fidelity over "
              f"{len(selected)} kernels: "
              f"{'OK' if not any('fidelity drift' in p for p in problems) else 'FAILED'}")
        print(f"check: toolchain present ({len(present)}): "
              f"{', '.join(present) if present else 'none'}")
        print(f"check: toolchain missing, cells stay PENDING here "
              f"({len(missing)}): "
              f"{', '.join(missing) if missing else 'none'}")
        print(f"check: remote target: {remote_host or 'local'} "
              f"({remote_arch})")
        if remote_host is not None:
            print(f"check: remote work: {default_remote_work(remote_host)} "
                  f"store: {remote_nix_store_root(remote_host)}")
        store = offline_store_status(remote_host)
        print(f"check: offline cabal store: {store['store_dir']} "
              f"(cabal {'present' if store['cabal_found'] else 'absent'}, "
              f"ghc-pkg {'present' if store['ghc_pkg_found'] else 'absent'})")
        print(f"check: cabal offline argv: {_esc_cmd(store['cabal_argv'])}")  # type: ignore[arg-type]
        print(f"check: ghc-pkg db argv: {_esc_cmd(store['ghc_pkg_argv'])}")  # type: ignore[arg-type]
        current_epoch = compute_matrix_epoch()
        current_sha = epoch_sha256(current_epoch)
        print(f"check: pkg-cas epoch: {epoch_fingerprint(current_epoch)}")
        print(f"check: epoch sha256: {current_sha} "
              f"(pinned: {expected_sha or 'none'})")
        if expected_sha is not None and current_sha != expected_sha:
            problems.append(
                "stale-pkg-cas-epoch: current epoch sha256 "
                f"{current_sha} != pinned --epoch {expected_sha}"
            )
        problems.extend(check_offline_store(remote_host))
        if problems:
            print("stackage-matrix --check FAILED:")
            for problem in problems:
                print(f"  - {problem}")
            return 2
        print(f"stackage-matrix --check OK "
              f"({len(smoke)} smoke packages, {len(variants)} variants)")
        return 0

    if args.merge_shards:
        paths: list[str] = []
        for pattern in args.merge_shards:
            # Note [B3 matrix single-pass shard glob]: each pattern was
            # sorted before extending ``paths``, but the merged list is
            # re-sorted globally below, so the per-pattern sort never
            # affects the final probe order and is dropped.
            expanded = glob.glob(pattern)
            paths.extend(expanded if expanded else [pattern])
        docs = []
        for path in sorted(set(paths)):
            try:
                doc = json.loads(Path(path).read_text(encoding="utf-8"))
            except (OSError, ValueError) as exc:
                print(f"error: cannot load shard {path}: {exc}", file=sys.stderr)
                return 2
            if not isinstance(doc, dict):
                print(f"error: shard {path} is not an object", file=sys.stderr)
                return 2
            docs.append(doc)
        if not docs:
            print("error: no shard documents to merge", file=sys.stderr)
            return 2
        if expected_sha is not None:
            stale: list[str] = []
            for path, doc in zip(sorted(set(paths)), docs):
                for problem in stale_partial_problems(
                        doc, expected_sha=expected_sha):
                    stale.append(f"{path}: {problem}")
            if stale:
                print("error: refusing to merge stale-epoch shard(s):",
                      file=sys.stderr)
                for problem in stale:
                    print(f"  - {problem}", file=sys.stderr)
                return 2
        cells, summary = merge_shards(docs)
        merged_epoch: dict[str, str] | None = None
        for doc in docs:
            cand = doc.get("pkg_cas_epoch")
            if isinstance(cand, dict) and cand:
                merged_epoch = dict(cand)
                break
        if merged_epoch is None:
            merged_epoch = compute_matrix_epoch()
        merged_doc = {
            "schema": SCHEMA,
            "tool": TOOL,
            "tool_version": TOOL_VERSION,
            "shard": "merged",
            "packages": sorted({k.split("\0")[0] for k in cells}),
            "variants": variants,
            "pkg_cas_epoch": dict(merged_epoch),
            "pkg_cas_epoch_fingerprint": epoch_fingerprint(merged_epoch),
            "epoch_sha256": epoch_sha256(merged_epoch),
            "cells": cells,
            "summary": summary,
            "remote_host": remote_host,
            "remote_arch": remote_arch,
        }
        out = Path(args.out)
        ingest_same_out = False
        if args.ingest_into is not None:
            ingest_path = Path(args.ingest_into)
            ingest_same_out = ingest_path.resolve() == out.resolve()
            try:
                merged_summary = ingest_docs_into_summary(
                    [merged_doc], ingest_path,
                    expected_host=remote_host,
                    expected_layer=layer if layer is not None else None,
                    expected_epoch=merged_epoch,
                    receipts=sorted(set(paths)))
            except ValueError as exc:
                print(f"error: refusing to ingest merged shards: {exc}",
                      file=sys.stderr)
                return 2
            print(f"ingested merged shards: "
                  f"{merged_summary['summary']['cells_total']} cells "
                  f"-> {ingest_path}")
        if not ingest_same_out:
            out.parent.mkdir(parents=True, exist_ok=True)
            out.write_text(json.dumps(merged_doc, indent=2, sort_keys=True) + "\n",
                           encoding="utf-8")
        print(f"merged {len(docs)} shard(s): {summary['cells_total']} cells, "
              f"{summary['conflicts_resolved']} conflicts resolved -> {out}")
        return 0

    if args.all_layer and args.packages:
        print("error: --all-layer is mutually exclusive with --packages",
              file=sys.stderr)
        return 2
    if args.all_layer and layer is None:
        print("error: --all-layer needs an explicit --layer L0..L3",
              file=sys.stderr)
        return 2
    if not args.all and not args.all_layer and not args.packages \
            and not args.wave:
        print("error: need one of --all, --all-layer, --packages, or --wave",
              file=sys.stderr)
        return 2
    smoke = load_smoke_set(repo)
    waves = parse_waves(args.wave or None)
    shard = parse_shard(args.shard)
    selected = select_packages(smoke, packages=args.packages, waves=waves,
                               shard=shard, layer=layer)
    shard_label = args.shard
    layer_label = f"layer {layer}" if layer else "all layers"

    if args.list_packages or args.dry_run:
        for pkg in selected:
            print(f"{pkg['wave']}\t{pkg['name']}-{pkg['version']}\t"
                  f"{pkg['profile']}\t{pkg.get('layer', 'L0')}")
        if args.dry_run:
            label = f"shard {shard_label}" if shard_label else "unsharded"
            suffix = (f", remote={remote_host} ({remote_arch})"
                      if remote_host is not None else "")
            if expected_sha is not None:
                suffix += f", epoch={expected_sha[:12]}"
            outlet = offline_store_status(remote_host)["store_dir"]
            print(f"dry-run: {len(selected)} packages x {len(variants)} "
                  f"variants = {len(selected) * len(variants)} cells "
                  f"({label}, {layer_label}, jobs={args.jobs}{suffix}, "
                  f"store={outlet})")
        return 0

    if args.jobs < 1:
        print("error: --jobs must be >= 1", file=sys.stderr)
        return 2
    if args.timeout <= 0:
        print("error: --timeout must be > 0", file=sys.stderr)
        return 2

    # Note [Remote-host execution gate]: cells execute in-process
    # wherever this driver runs, and per-cell provenance records the
    # executing host. Executing here for a *different* arch family
    # would misattribute results to the remote host (INV-TEST-002), so
    # a mismatched --remote-host fails closed with the exact
    # copy-pasteable remote_ssh.sh command instead. Run this driver on
    # the target (or a same-arch machine) with the same --remote-host
    # to execute the Linux L0 campaign there.
    here = local_os_arch()
    if remote_host is not None and remote_arch != here:
        print(f"error: --remote-host {remote_host} targets {remote_arch}, "
              f"but this driver runs on {here}; refusing to execute "
              "here to avoid misattributed provenance",
              file=sys.stderr)
        cmd = remote_driver_command(
            remote_host, list(argv) if argv is not None else sys.argv[1:])
        print("run on the target instead:", file=sys.stderr)
        print("  " + " ".join(cmd), file=sys.stderr)
        return 2

    # Note [Pinned-epoch preflight]: with ``--epoch`` the current source
    # epoch must match before any cell executes; otherwise this run
    # would stamp a drifted epoch and every downstream gate would have
    # to refuse it. Fail closed here with ``--out`` untouched.
    current_epoch = compute_matrix_epoch()
    if expected_sha is not None \
            and epoch_sha256(current_epoch) != expected_sha:
        print(f"error: stale-pkg-cas-epoch: current epoch sha256 "
              f"{epoch_sha256(current_epoch)} != pinned --epoch "
              f"{expected_sha}; refusing to execute", file=sys.stderr)
        return 2
    out = Path(args.out)
    # A claimed-full wave (``--all-layer`` without wave/shard slicing)
    # must cover every expected cell with a current-epoch stamp; shards
    # and slices stay legitimately partial until merged.
    require_complete = bool(args.all_layer) and not args.wave \
        and shard is None and not args.packages
    wanted_keys = expected_cell_keys(
        sorted({p["name"] for p in selected}), variants) \
        if require_complete else None
    if out.is_file() and expected_sha is not None:
        # Pre-execution stale-cache gate (INV-COMP-008): never merge
        # into, and never overwrite, a drifted cached receipt.
        try:
            cached = json.loads(out.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            print(f"error: existing --out {out} is unreadable: {exc}; "
                  "refusing to overwrite", file=sys.stderr)
            return 2
        if not isinstance(cached, dict):
            print(f"error: existing --out {out} is not a matrix doc; "
                  "refusing to overwrite", file=sys.stderr)
            return 2
        gate = stale_partial_problems(
            cached, expected_sha=expected_sha,
            expected_keys=wanted_keys, require_complete=require_complete)
        if gate:
            print(f"error: refusing stale/partial cached --out {out}:",
                  file=sys.stderr)
            for problem in gate:
                print(f"  - {problem}", file=sys.stderr)
            return 2
    doc = run_shard(selected, variants, timeout=args.timeout, jobs=args.jobs,
                    shard_label=shard_label, epoch=current_epoch)
    if layer is not None:
        doc["layer"] = layer
    doc["remote_host"] = remote_host
    doc["remote_arch"] = remote_arch
    out.parent.mkdir(parents=True, exist_ok=True)
    if out.is_file():
        # Additive slice merge: a ``--variant`` slice must never clobber
        # pre-existing executed cells (e.g. the stock oracle baseline).
        # Executed records outrank PENDING via merge_shards; a corrupt
        # existing file fails closed instead of being overwritten.
        try:
            existing = json.loads(out.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            print(f"error: existing --out {out} is unreadable: {exc}; "
                  "refusing to overwrite", file=sys.stderr)
            return 2
        if expected_sha is not None:
            gate = stale_partial_problems(
                existing, expected_sha=expected_sha,
                expected_keys=wanted_keys,
                require_complete=require_complete)
            if gate:
                print(f"error: refusing stale/partial cached --out {out}:",
                      file=sys.stderr)
                for problem in gate:
                    print(f"  - {problem}", file=sys.stderr)
                return 2
        try:
            doc = merge_slice_into_existing(existing, doc, shard_label)
        except ValueError as exc:
            print(f"error: existing --out {out} is not a matrix doc "
                  f"({exc}); refusing to overwrite", file=sys.stderr)
            return 2
        if expected_sha is not None and doc.get("epoch_sha256") \
                != expected_sha:
            print(f"error: stale-pkg-cas-epoch: merged doc epoch "
                  f"{doc.get('epoch_sha256')!r} != pinned --epoch "
                  f"{expected_sha}; refusing to write", file=sys.stderr)
            return 2
        if require_complete and wanted_keys is not None:
            gate = stale_partial_problems(
                doc, expected_sha=expected_sha,
                expected_keys=wanted_keys, require_complete=True)
            if gate:
                print(f"error: refusing partial merged --out {out}:",
                      file=sys.stderr)
                for problem in gate:
                    print(f"  - {problem}", file=sys.stderr)
                return 2
        doc["remote_host"] = remote_host
        doc["remote_arch"] = remote_arch
        if layer is not None:
            doc["layer"] = layer
    ingest_same_out = False
    if args.ingest_into is not None:
        ingest_path = Path(args.ingest_into)
        ingest_same_out = ingest_path.resolve() == out.resolve()
        try:
            ingest_docs_into_summary(
                [doc], ingest_path, expected_host=remote_host,
                expected_layer=layer, expected_epoch=current_epoch,
                receipts=[str(out)])
        except ValueError as exc:
            print(f"error: refusing to ingest into {ingest_path}: {exc}",
                  file=sys.stderr)
            return 2
        print(f"ingested {doc['summary']['cells_total']} cells "
              f"-> {ingest_path}")
    if not ingest_same_out:
        out.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n",
                       encoding="utf-8")
    counts = doc["summary"]["status_counts"]
    print(f"wrote {out}: {doc['summary']['cells_total']} cells "
          f"({', '.join(f'{k}={counts.get(k, 0)}' for k in CELL_STATUSES)})")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
