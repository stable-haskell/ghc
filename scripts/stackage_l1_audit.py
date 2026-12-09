#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Stackage L1/L2 (& L0/L3) audit and Linux-9 shard planner (w262-10).

Audits the packages selected from the single source of truth --
``scripts/run_stackage_matrix.py`` (``STACKAGE_LAYERS``,
``load_smoke_set``, ``layer_of``, ``parse_layer``,
``select_packages`` sharding semantics) and the variant registry
``scripts/compiler_variants.py`` (``VARIANT_ORDER`` / ``VARIANT_BY_KEY``)
-- against:

* offline tarball pins in ``nix/hackage-tarballs.nix`` (exact
  ``<name>-<version>`` ``.tar.gz`` fetchurl pins), and
* the Nix-flake C-library closure required by ``INV-FFI-004``
  (``zlib``, ``pcre``, ``openssl``, ``sqlite``, ``libsodium``,
  ``secp256k1``, ``blst``), provisioned only via pinned Nix flakes:
  nixpkgs attributes in ``flake.nix`` shells / ``nixpkgsLib`` entries,
  and the ``iohk-nix`` crypto schema (``libsodium-vrf`` / ``secp256k1``
  / ``blst`` in ``nix/flagship-native-deps.nix``).  Non-Nix paths
  (``/usr/local``, ``/opt/homebrew``, ``/usr/lib`` — never
  ``/nix/store``) are refused outright, and stock-nixpkgs ``libsodium``
  is never a cardano-style provider (only the ``libsodium-vrf``
  iohk-nix spelling provisions canonical ``libsodium``).

Readiness is classified per variant for ``stock-stable-ghc``,
``ghc-ng-ncg``, ``ghc-ng-llvm`` and ``temurin-jar``: ``ready`` iff the
exact tarball is pinned offline and every required C library is
Nix-provisioned with no refused path.  Missing tarballs / missing
C libraries are honest ``blocked`` classifications (with reasons);
structural defects -- cyclic dependencies, unknown variants, unknown
C libraries, duplicate packages, refused paths -- are problems that
fail closed (exit 2), in particular under ``--check``.

Usage::

    python3 scripts/stackage_l1_audit.py --layer L1 --shards 9 \\
        --json-out /tmp/stackage-l1-plan.json
    python3 scripts/stackage_l1_audit.py --layer L2 --shards 9 --check \\
        --packages-file /tmp/l2.json --json-out /tmp/stackage-l2-plan.json

Without ``--packages-file`` the pinned smoke set
(``docs/reports/stackage-914-conformance.json`` via
``run_stackage_matrix.load_smoke_set``) is audited; ``--layer`` then
selects its slice (currently L0-only, so ``--layer L1`` honestly
audits zero packages until an L1 snapshot lands).
"""

from __future__ import annotations

import argparse
import json
import re
import sys
from pathlib import Path

try:  # package-style import (``python3 -m scripts.stackage_l1_audit``)
    from scripts import run_stackage_matrix as matrix
    from scripts.compiler_variants import VARIANT_BY_KEY, VARIANT_ORDER
except ImportError:  # direct ``scripts/`` execution
    import run_stackage_matrix as matrix  # type: ignore[no-redef]
    from compiler_variants import VARIANT_BY_KEY, VARIANT_ORDER  # type: ignore[no-redef]

REPO = Path(__file__).resolve().parents[1]

TOOL = "stackage_l1_audit.py"
TOOL_VERSION = "1.0"
SCHEMA = 1

#: Canonical Linux campaign host for the sharded wave plans.
REMOTE_HOST = "x86_64-linux-9"
REMOTE_ARCH = "x86_64-linux"
#: Default shard count for a Linux-9 wave (one shard per campaign slot).
DEFAULT_SHARDS = 9

#: Variants audited by default, in canonical ``VARIANT_ORDER`` order.
AUDIT_VARIANTS: tuple[str, ...] = (
    "stock-stable-ghc",
    "ghc-ng-ncg",
    "ghc-ng-llvm",
    "temurin-jar",
)

#: INV-FFI-004 C-library closure audited here (canonical names).
REQUIRED_C_LIBS: tuple[str, ...] = (
    "zlib", "pcre", "openssl", "sqlite", "libsodium", "secp256k1", "blst",
)

#: Spelling aliases -> canonical INV-FFI-004 library name.
CLIB_ALIASES: dict[str, str] = {
    "zlib": "zlib",
    "libz": "zlib",
    "pcre": "pcre",
    "pcre2": "pcre",
    "openssl": "openssl",
    "ssl": "openssl",
    "libssl": "openssl",
    "sqlite": "sqlite",
    "sqlite3": "sqlite",
    "libsodium": "libsodium",
    "libsodium-vrf": "libsodium",
    "sodium": "libsodium",
    "secp256k1": "secp256k1",
    "libsecp256k1": "secp256k1",
    "blst": "blst",
    "libblst": "blst",
}

#: Path prefixes that must never provision a C library (INV-FFI-004).
REFUSED_PREFIXES: tuple[str, ...] = ("/usr/local", "/opt/homebrew", "/usr/lib")

_PIN_RE = re.compile(
    r'"(?P<key>[^"]+)"\s*=\s*fetchurl\s*\{\s*'
    r'url\s*=\s*"(?P<url>[^"]+)"\s*;\s*'
    r'sha256\s*=\s*"(?P<sha256>[^"]+)"',
    re.DOTALL,
)
_FLAKE_PKGS_RE = re.compile(r"packages\s*=\s*with\s+pkgs\s*;\s*\[(?P<body>[^\]]*)\]")
_NIXPKGS_LIB_RE = re.compile(r'nixpkgsLib\s+"(?P<lib>[^"]+)"')
_CRYPTO_KEY_RE = re.compile(
    r"^\s+(?P<lib>libsodium-vrf|secp256k1|blst)\s*=\s*\[", re.MULTILINE
)


def layer_definitions() -> dict:
    """Canonical layer definitions -- the matrix module's own table."""
    return matrix.STACKAGE_LAYERS


def canonical_clib(raw: object) -> str:
    """Canonical INV-FFI-004 name for a C-library spelling (lower-cased)."""
    name = str(raw).strip().lower()
    return CLIB_ALIASES.get(name, name)


def parse_tarball_pins(text: str) -> dict[str, dict[str, str]]:
    """Parse ``nix/hackage-tarballs.nix`` fetchurl pins by ``name-version``."""
    pins: dict[str, dict[str, str]] = {}
    for m in _PIN_RE.finditer(text):
        pins[m.group("key")] = {"url": m.group("url"),
                                "sha256": m.group("sha256")}
    return pins


def _provision(prov: dict, raw_lib: str, *, provider_lib: str,
               provenance: str) -> None:
    canon = canonical_clib(provider_lib)
    if canon not in REQUIRED_C_LIBS:
        return
    entry = {"provider_lib": provider_lib, "provenance": provenance}
    existing = prov.get(canon)
    # iohk-nix crypto provenance wins over a nixpkgs spelling so the
    # libsodium-vrf requirement stays visible.
    if existing is None or "iohk" in provenance:
        prov[canon] = entry


def nix_provisioned_clibs(flake_text: str, flagship_text: str) -> dict[str, dict]:
    """C libraries provisioned by the pinned Nix closure in the two files.

    nixpkgs provenance: identifiers in ``packages = with pkgs; [...]``
    shells of ``flake.nix`` and ``nixpkgsLib "<lib>"`` entries of
    ``nix/flagship-native-deps.nix``.  iohk-nix provenance: the
    ``libsodium-vrf`` / ``secp256k1`` / ``blst`` pinnedcrypto store-path
    keys.  Mentions in prose/comments (e.g. "openssl refused") never
    count as provisioning.
    """
    prov: dict[str, dict] = {}
    for m in _FLAKE_PKGS_RE.finditer(flake_text):
        for ident in re.findall(r"[A-Za-z0-9_.-]+", m.group("body")):
            _provision(prov, ident, provider_lib=ident,
                       provenance="nixpkgs:flake.lock (pinned flake shell)")
    for m in _NIXPKGS_LIB_RE.finditer(flagship_text):
        _provision(prov, m.group("lib"), provider_lib=m.group("lib"),
                   provenance='nixpkgs:nixpkgsLib "%s" (pinned via flake.lock)'
                              % m.group("lib"))
    for m in _CRYPTO_KEY_RE.finditer(flagship_text):
        _provision(prov, m.group("lib"), provider_lib=m.group("lib"),
                   provenance="iohk-nix:iohkNix.overlays.crypto (pinned)")
    return prov


def validate_variants(variants: list[str]) -> list[str]:
    """Canonical-order audit variants; fail closed on unknown keys."""
    picked: list[str] = []
    seen: set[str] = set()
    for raw in variants:
        key = str(raw).strip()
        if not key:
            continue
        if key not in VARIANT_BY_KEY:
            raise ValueError(
                "unknown variant %r, want one of %s"
                % (raw, ", ".join(VARIANT_ORDER)))
        if key not in seen:
            seen.add(key)
            picked.append(key)
    order = {k: i for i, k in enumerate(VARIANT_ORDER)}
    return sorted(picked, key=lambda k: order[k])


def parse_shard_count(raw: object) -> int:
    """Validate ``--shards``; fail closed on anything but an int >= 1."""
    try:
        count = int(str(raw))
    except (TypeError, ValueError):
        raise ValueError("bad --shards %r, need an integer >= 1" % (raw,))
    if isinstance(raw, bool) or count < 1:
        raise ValueError("bad --shards %r, need an integer >= 1" % (raw,))
    return count


def plan_shards(packages: list[dict], nshards: int) -> list[list[dict]]:
    """Deterministic round-robin shards over wave/name-sorted *packages*.

    Mirrors :func:`run_stackage_matrix.select_packages` sharding
    (sorted by ``(wave, name)``; shard ``k`` owns indices ``i`` with
    ``i % N == k - 1``) so shard ``K/N`` here covers exactly the
    packages ``--shard K/N`` would select there.
    """
    count = parse_shard_count(nshards)
    ordered = sorted(packages, key=lambda p: (p.get("wave", 0), p["name"]))
    plan: list[list[dict]] = [[] for _ in range(count)]
    for i, pkg in enumerate(ordered):
        plan[i % count].append(pkg)
    return plan


def _names_from(value: object) -> list[str]:
    out: list[str] = []
    if isinstance(value, list):
        for item in value:
            if isinstance(item, dict) and isinstance(item.get("name"), str):
                out.append(item["name"])
            elif isinstance(item, str) and item.strip():
                out.append(item.strip())
    return out


def _package_clibs(pkg: dict) -> list[str]:
    for field in ("clibs", "cLibs", "nativeLibs", "native_libs",
                  "extraLibraries", "extra_libraries"):
        names = _names_from(pkg.get(field))
        if names:
            return names
    return []


def _package_deps(pkg: dict) -> list[str]:
    for field in ("depends", "dependencies", "deps"):
        names = _names_from(pkg.get(field))
        if names:
            return names
    return []


def _package_clib_paths(pkg: dict) -> dict[str, str]:
    for field in ("clibPaths", "clib_paths", "nativeLibPaths"):
        raw = pkg.get(field)
        if isinstance(raw, dict):
            return {str(k): str(v) for k, v in raw.items()}
    return {}


def find_cycles(packages: list[dict]) -> list[str]:
    """One deterministic cycle report per DFS back-edge (sorted order)."""
    deps = {p["name"]: sorted(set(_package_deps(p))) for p in packages}
    known = set(deps)
    problems: list[str] = []
    state: dict[str, int] = {}  # 0=unvisited 1=in-stack 2=done
    stack: list[str] = []

    def visit(node: str) -> None:
        state[node] = 1
        stack.append(node)
        for dep in deps.get(node, []):
            if dep not in known:
                continue  # external/boot dependency: not our cycle
            mark = state.get(dep, 0)
            if mark == 1:
                cycle = stack[stack.index(dep):] + [dep]
                problems.append(
                    "cyclic dependency: %s" % " -> ".join(cycle))
            elif mark == 0:
                visit(dep)
        stack.pop()
        state[node] = 2

    for name in sorted(known):
        if state.get(name, 0) == 0:
            visit(name)
    return problems


def is_refused_path(path: str) -> bool:
    """True iff *path* is off-store provisioning (INV-FFI-004 refusal)."""
    cleaned = str(path).strip()
    if cleaned.startswith("/nix/store/"):
        return False
    return any(cleaned == p or cleaned.startswith(p + "/")
               for p in REFUSED_PREFIXES) or "homebrew" in cleaned.lower()


def build_audit(*, packages: list[dict], layer: str, shards: int,
                variants: list[str], pins: dict[str, dict[str, str]],
                provisioned: dict[str, dict]) -> dict:
    """Audit *packages* (already layer-selected) into a plan document."""
    problems: list[str] = []
    variant_keys = validate_variants(variants)
    if matrix.LAYER_ORDER and layer not in matrix.LAYER_ORDER \
            and layer != "all":
        raise ValueError("bad layer %r, want one of %s"
                         % (layer, ", ".join(matrix.LAYER_ORDER)))

    names = [str(p.get("name", "")) for p in packages]
    seen: set[str] = set()
    for name in names:
        if name in seen:
            problems.append("duplicate package %r" % (name,))
        seen.add(name)

    problems.extend(find_cycles(packages))
    plan = plan_shards(packages, shards)
    shard_of: dict[str, int] = {}
    for idx, shard in enumerate(plan, start=1):
        for pkg in shard:
            shard_of.setdefault(str(pkg["name"]), idx)

    audited: list[dict] = []
    ready_count = 0
    for pkg in sorted(packages, key=lambda p: (p.get("wave", 0), p["name"])):
        name = str(pkg["name"])
        version = str(pkg.get("version", "unknown"))
        pkg_layer = pkg.get("layer") if pkg.get("layer") in matrix.STACKAGE_LAYERS \
            else matrix.layer_of(pkg)
        wave = pkg.get("wave") if isinstance(pkg.get("wave"), int) else 0
        key = "%s-%s" % (name, version)
        pin = pins.get(key)
        pinned_versions = sorted(
            k[len(name) + 1:] for k in pins
            if k.startswith(name + "-") and len(k) > len(name) + 1
            and k[len(name) + 1].isdigit())

        reasons: list[str] = []
        if pin is None:
            reasons.append("missing-tarball")
        clib_rows: list[dict] = []
        for raw in _package_clibs(pkg):
            canon = canonical_clib(raw)
            if canon not in REQUIRED_C_LIBS:
                problems.append(
                    "package %s: unknown C library %r outside the "
                    "INV-FFI-004 closure (%s)"
                    % (name, raw, ", ".join(REQUIRED_C_LIBS)))
                clib_rows.append({"name": str(raw), "canonical": canon,
                                  "status": "unknown", "provider": None})
                reasons.append("unknown-clib:%s" % (raw,))
                continue
            prov = provisioned.get(canon)
            clib_rows.append({
                "name": str(raw),
                "canonical": canon,
                "status": "nix-provisioned" if prov else "missing",
                "provider": prov,
            })
            if prov is None:
                reasons.append("missing-clib:%s" % (canon,))

        refused: list[str] = []
        for lib, path in sorted(_package_clib_paths(pkg).items()):
            if is_refused_path(path):
                refused.append(path)
                problems.append(
                    "package %s: refused non-Nix C library path %s for %s "
                    "(INV-FFI-004)" % (name, path, lib))
        if refused:
            reasons.append("refused-non-nix-path")

        readiness = {
            v: ("ready" if not reasons else "blocked") for v in variant_keys
        }
        if readiness and set(readiness.values()) == {"ready"}:
            ready_count += 1
        audited.append({
            "name": name,
            "version": version,
            "layer": pkg_layer,
            "wave": wave,
            "shard": shard_of.get(name),
            "dependencies": sorted(set(_package_deps(pkg))),
            "tarball": {
                "pinned": pin is not None,
                "key": key if pin is not None else None,
                "url": pin["url"] if pin else None,
                "sha256": pin["sha256"] if pin else None,
                "pinned_versions": pinned_versions,
            },
            "required_clibs": [r["canonical"] for r in clib_rows],
            "clibs": clib_rows,
            "refused_paths": refused,
            "readiness": readiness,
            "reasons": reasons,
        })

    return {
        "schema": SCHEMA,
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "inv": "INV-FFI-004",
        "layer": layer,
        "host": REMOTE_HOST,
        "remote_arch": REMOTE_ARCH,
        "variants": variant_keys,
        "shards": parse_shard_count(shards),
        "shard_plan": [
            {"shard": i, "packages": [p["name"] for p in shard]}
            for i, shard in enumerate(plan, start=1)
        ],
        "packages": audited,
        "summary": {
            "total": len(audited),
            "ready": ready_count,
            "blocked": len(audited) - ready_count,
        },
        "problems": problems,
        "ok": not problems,
    }


def load_packages(repo: Path, packages_file: str | None,
                  layer: str | None) -> list[dict]:
    """Load package records; ``--packages-file`` wins over the smoke set."""
    if packages_file is not None:
        try:
            raw = json.loads(Path(packages_file).read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            raise SystemExit(
                "error: cannot load --packages-file %s: %s"
                % (packages_file, exc))
        items = raw.get("packages") if isinstance(raw, dict) else raw
        if not isinstance(items, list) or not items:
            raise SystemExit(
                "error: --packages-file %s has no package list"
                % (packages_file,))
        out: list[dict] = []
        for entry in items:
            if not isinstance(entry, dict) \
                    or not isinstance(entry.get("name"), str):
                raise SystemExit("error: malformed package entry %r" % (entry,))
            rec = dict(entry)
            rec["version"] = str(entry.get("version", "unknown"))
            rec["wave"] = entry.get("wave") if isinstance(
                entry.get("wave"), int) else 0
            if rec.get("layer") not in matrix.STACKAGE_LAYERS:
                rec["layer"] = layer if layer in matrix.STACKAGE_LAYERS else "L0"
            out.append(rec)
        return out
    return matrix.load_smoke_set(repo)


def build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(
        description="Audit Stackage L1/L2 packages and plan Linux-9 shards")
    p.add_argument("--layer", default="L1",
                   help="L0, L1, L2, L3 or all (default: L1)")
    p.add_argument("--shards", default=str(DEFAULT_SHARDS),
                   help="shard count N (default: %d)" % DEFAULT_SHARDS)
    p.add_argument("--variant", action="append", dest="variants",
                   help="audit variant (repeatable; default: %s)"
                        % ", ".join(AUDIT_VARIANTS))
    p.add_argument("--packages-file",
                   help="JSON list of {name, version, ...} packages")
    p.add_argument("--tarballs",
                   help="hackage-tarballs.nix path "
                        "(default: <repo>/nix/hackage-tarballs.nix)")
    p.add_argument("--flake", help="flake.nix path (default: <repo>/flake.nix)")
    p.add_argument("--flagship-nix",
                   help="flagship-native-deps.nix path "
                        "(default: <repo>/nix/flagship-native-deps.nix)")
    p.add_argument("--repo-root", default=str(REPO))
    p.add_argument("--json-out", help="write the audit/plan JSON here")
    p.add_argument("--check", action="store_true",
                   help="fail closed (exit 2) on any problem")
    return p


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    repo = Path(args.repo_root)
    try:
        layer = matrix.parse_layer(args.layer) or "all"
        shards = parse_shard_count(args.shards)
        variant_keys = validate_variants(
            args.variants if args.variants else list(AUDIT_VARIANTS))
        packages = load_packages(repo, args.packages_file,
                                 None if layer == "all" else layer)
        if layer != "all":
            packages = [p for p in packages if matrix.layer_of(p) == layer]
        pins = parse_tarball_pins(
            Path(args.tarballs or repo / "nix/hackage-tarballs.nix")
            .read_text(encoding="utf-8"))
        flake_text = Path(args.flake or repo / "flake.nix").read_text(
            encoding="utf-8")
        flagship_text = Path(
            args.flagship_nix or repo / "nix/flagship-native-deps.nix"
        ).read_text(encoding="utf-8")
        provisioned = nix_provisioned_clibs(flake_text, flagship_text)
        doc = build_audit(packages=packages, layer=layer, shards=shards,
                          variants=variant_keys, pins=pins,
                          provisioned=provisioned)
    except SystemExit as exc:
        print(str(exc), file=sys.stderr)
        return 2
    except (ValueError, OSError) as exc:
        print("error: %s" % (exc,), file=sys.stderr)
        return 2

    text = json.dumps(doc, indent=2, sort_keys=True) + "\n"
    if args.json_out:
        Path(args.json_out).write_text(text, encoding="utf-8")
    else:
        sys.stdout.write(text)
    if doc["problems"]:
        for problem in doc["problems"]:
            print("error: %s" % (problem,), file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
