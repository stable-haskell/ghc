#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Offline Nix-flake preflight for Flagships Wave 2 (w262-09).

Checks, for ``cabal-install``, ``pandoc``, ``postgrest``, ``xmonad``,
``agda`` and ``darcs`` (from ``docs/reports/flagship-apps-status.json``
where present), whether an offline build could start honestly:

* a real Hackage tarball pin in ``nix/hackage-tarballs.nix``
  (``<name>-<version>`` with url + sha256), and
* a known compiler variant from ``scripts/compiler_variants.py``
  backed by the pinned ``ghc-src`` in ``flake.lock``, and
* every required native C/C++ library resolved from the pinned Nix
  flake (``flake.nix`` / ``flake.lock`` nixpkgs pin, plus
  ``nix/flagship-native-deps.nix`` when present) -- ``INV-FFI-004``;
  Homebrew (``/opt/homebrew``), ``/usr/local`` and other ad-hoc system
  prefixes are refused, never counted as provisioning.

``INV-TEST-004`` honesty: an app is reported ``ready`` only when the
tarball pin, the compiler and *all* native C deps verify.  Otherwise
the status is the first gap in tarball -> C-lib -> compiler order
(``missing-offline-tarball`` / ``missing-nix-c-lib`` /
``missing-compiler``), with the full gap list recorded per app, or
``refused-non-nix-path`` when a required lib is provisioned from a
refused prefix.  Gaps are outcomes, not crashes: ``--check`` exits 0
when the preflight completes (``--strict`` exits 1 if any selected app
is not ``ready``); usage errors, missing/corrupt inputs and attempts
to overwrite ``docs/reports/flagship-apps-status.json`` exit 2.

The probe is strictly read-only against the repository: it never
mutates ``docs/reports/flagship-apps-status.json`` (refusing that as
``--json-out`` altogether) and only writes the ``--json-out`` file on
``--check``.  ``--dry-run`` prints the plan as JSON and writes nothing.

Standard library only; no network.  ``--root`` overrides the repository
root (used by the triad tests with fixture roots).
"""
from __future__ import annotations

import argparse
import hashlib
import json
import re
import sys
from pathlib import Path

TOOL = "flagships_wave2_probe.py"
TOOL_VERSION = "1.0"
SCHEMA = 1

WAVE2_APPS: tuple[str, ...] = (
    "cabal-install", "pandoc", "postgrest", "xmonad", "agda", "darcs",
)

#: Required native C/C++ libs per app (canonical ids; see
#: ``C_LIB_TOKENS``).  ``cabal-install``/``pandoc`` mirror the
#: ``nix/flagship-native-deps.nix`` commonNative sets; the others are
#: the system libraries their upstream builds link (postgrest -> libpq,
#: xmonad -> X11 stack).  Crypto libs (secp256k1/libsodium) are in the
#: token table and the iohk-nix special case in ``resolve_c_lib`` even
#: though no Wave 2 app below requires them directly.
REQUIRED_C_LIBS: dict[str, tuple[str, ...]] = {
    "cabal-install": ("zlib", "libffi", "gmp"),
    "pandoc": ("zlib", "sqlite"),
    "postgrest": ("libpq", "zlib"),
    "xmonad": ("X11", "libXext", "libXinerama"),
    "agda": ("zlib", "libffi", "ncurses"),
    "darcs": ("zlib", "sqlite"),
}

#: Nix tokens that provision each canonical C lib from the pinned
#: nixpkgs in ``flake.lock`` (``postgresql`` provides ``libpq`` via
#: ``postgresql.lib``; nixpkgs spells the X11 libs ``libX11`` etc.).
C_LIB_TOKENS: dict[str, tuple[str, ...]] = {
    "zlib": ("zlib",),
    "sqlite": ("sqlite",),
    "libpq": ("libpq", "postgresql"),
    "pq": ("libpq", "postgresql"),
    "X11": ("libX11", "xorg.libX11"),
    "libXext": ("libXext",),
    "libXinerama": ("libXinerama",),
    "libX11": ("libX11",),
    "secp256k1": ("secp256k1",),
    "libsodium": ("libsodium",),
    "libsodium-vrf": ("libsodium-vrf",),
    "gmp": ("gmp",),
    "libffi": ("libffi",),
    "ncurses": ("ncurses",),
}

#: Prefixes that must never provision a flagship native lib
#: (``INV-FFI-004``; mirrors ``nix/flagship-native-deps.nix``).
REFUSED_PREFIXES: tuple[str, ...] = ("/opt/homebrew", "/usr/local", "/usr/lib")

#: Libs that, for VRF/cardano use, must come from iohk-nix crypto
#: overlay -- stock nixpkgs ``libsodium`` is refused for ``libsodium-vrf``.
IOHK_CRYPTO_LIBS: tuple[str, ...] = ("secp256k1", "libsodium-vrf", "blst")

STATUS_READY = "ready"
STATUS_MISSING_TARBALL = "missing-offline-tarball"
STATUS_MISSING_C_LIB = "missing-nix-c-lib"
STATUS_MISSING_COMPILER = "missing-compiler"
STATUS_REFUSED = "refused-non-nix-path"

INPUT_FILES: tuple[str, ...] = (
    "nix/hackage-tarballs.nix",
    "flake.nix",
    "flake.lock",
    "scripts/compiler_variants.py",
    "docs/reports/flagship-apps-status.json",
)
# Extra evidence for C-lib resolution when present (not required input).
EXTRA_EVIDENCE_FILES: tuple[str, ...] = ("nix/flagship-native-deps.nix",)

_PIN_RE = re.compile(
    r'"([^"]+)"\s*=\s*fetchurl\s*\{\s*url\s*=\s*"([^"]+)"\s*;'
    r'\s*sha256\s*=\s*"([^"]+)"\s*;\s*\}',
    re.DOTALL,
)


def _sha256_file(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def parse_tarball_pins(text: str) -> dict[str, dict[str, str]]:
    """Parse ``nix/hackage-tarballs.nix`` fetchurl pins by stem."""
    pins: dict[str, dict[str, str]] = {}
    for stem, url, sha in _PIN_RE.findall(text):
        pins[stem] = {"url": url, "sha256": sha}
    return pins


def load_variants(root: Path) -> dict[str, dict]:
    """Import ``scripts/compiler_variants.py`` under ``root``."""
    import importlib.util

    path = root / "scripts" / "compiler_variants.py"
    spec = importlib.util.spec_from_file_location(
        "w262_compiler_variants_probe", path)
    if spec is None or spec.loader is None:
        raise ValueError(f"cannot load compiler variants from {path}")
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return {v["key"]: v for v in module.variant_dicts()}


def _token_present(token: str, text: str) -> bool:
    return re.search(r"(?<![A-Za-z0-9_-])" + re.escape(token) +
                     r"(?![A-Za-z0-9_-])", text) is not None


def resolve_c_lib(lib: str, evidence_texts: dict[str, str],
                  nixpkgs_locked: bool) -> dict:
    """Resolve one required C lib against pinned-flake evidence.

    ``evidence_texts`` maps repo-relative path -> file text.  A refused
    prefix provisioning the lib (mentioned on a line naming the lib's
    nix token, or a ``<lib> = "/opt/homebrew/..."`` style assignment)
    fails closed as ``refused-non-nix-path`` *before* any pinned-token
    credit, so a Homebrew path can never masquerade as Nix provisioning.
    """
    tokens = C_LIB_TOKENS.get(lib, (lib,))
    refused_hits: list[str] = []
    for rel, text in evidence_texts.items():
        for line in text.splitlines():
            if any(p in line for p in REFUSED_PREFIXES) and (
                    lib in line or any(t in line for t in tokens)):
                # The refusal *declarations* in flagship-native-deps.nix
                # name refused prefixes in a list/comment without
                # provisioning a lib; a provisioning line assigns the
                # prefix to the lib. Require '=' or ':' assignment.
                if "=" in line or ":=" in line:
                    refused_hits.append(f"{rel}: {line.strip()}")
    if refused_hits:
        return {"lib": lib, "status": STATUS_REFUSED,
                "nix_tokens": list(tokens), "evidence": refused_hits,
                "detail": "provisioned from refused non-Nix prefix "
                          "(INV-FFI-004)"}
    if lib == "libsodium-vrf":
        iohk_ok = any("iohkNix.overlays.crypto" in t or
                      "iohk-nix" in t for t in evidence_texts.values())
        plain = any(_token_present("libsodium", t) and
                    not _token_present("libsodium-vrf", t)
                    for t in evidence_texts.values())
        if plain and not iohk_ok:
            return {"lib": lib, "status": STATUS_MISSING_C_LIB,
                    "nix_tokens": list(tokens), "evidence": [],
                    "detail": "stock nixpkgs libsodium refused for "
                              "libsodium-vrf (INV-FFI-004); iohk-nix "
                              "crypto overlay required"}
    hits = [rel for rel, text in evidence_texts.items()
            if any(_token_present(tok, text) for tok in tokens)]
    if hits and nixpkgs_locked:
        return {"lib": lib, "status": "pinned-flake",
                "nix_tokens": list(tokens), "evidence": hits,
                "detail": "pinned via flake.nix/flake.lock nixpkgs"}
    detail = ("lib token present but nixpkgs not locked in flake.lock"
              if hits else "no pinned Nix provision in flake evidence")
    return {"lib": lib, "status": STATUS_MISSING_C_LIB,
            "nix_tokens": list(tokens), "evidence": hits, "detail": detail}


def build_preflight(root: Path, apps: list[str],
                    variant: str | None) -> dict:
    """Run the offline preflight over ``root`` (read-only)."""
    inputs: dict[str, dict] = {}
    texts: dict[str, str] = {}
    for rel in INPUT_FILES:
        p = root / rel
        if not p.is_file():
            raise ValueError(f"missing required input: {rel}")
        texts[rel] = p.read_text(encoding="utf-8")
        inputs[rel] = {"exists": True, "sha256": _sha256_file(p)}
    evidence: dict[str, str] = {rel: texts[rel] for rel in
                                ("flake.nix",)}
    for rel in EXTRA_EVIDENCE_FILES:
        p = root / rel
        if p.is_file():
            evidence[rel] = p.read_text(encoding="utf-8")
            inputs[rel] = {"exists": True, "sha256": _sha256_file(p)}

    lock = json.loads(texts["flake.lock"])
    nodes = lock.get("nodes", {})
    nixpkgs_node = nodes.get("nixpkgs", {})
    locked = nixpkgs_node.get("locked", {})
    nixpkgs_locked = bool(locked.get("rev")) and bool(locked.get("narHash"))
    ghc_src_locked = bool(nodes.get("ghc-src", {}).get("locked", {})
                          .get("rev"))

    variants = load_variants(root)
    if variant is not None and variant not in variants:
        raise ValueError(
            f"unknown variant {variant!r}; known: {sorted(variants)}")

    status_doc = json.loads(
        texts["docs/reports/flagship-apps-status.json"])
    status_by_name = {a.get("name"): a for a in status_doc.get("apps", [])
                      if isinstance(a, dict)}

    pins = parse_tarball_pins(texts["nix/hackage-tarballs.nix"])

    app_reports: list[dict] = []
    for name in apps:
        entry = status_by_name.get(name)
        version = entry.get("version") if entry else None
        stem = f"{name}-{version}" if version else None
        pin = pins.get(stem) if stem else None
        if pin is None and version is None:
            # No status version: any pinned stem for this package counts
            # as a tarball (recorded verbatim), none here => gap.
            candidates = sorted(k for k in pins
                                if k.startswith(f"{name}-"))
            if candidates:
                stem = candidates[0]
                pin = pins[stem]
        tarball_ok = pin is not None and bool(pin.get("url")) and \
            bool(pin.get("sha256"))

        c_libs = [resolve_c_lib(lib, evidence, nixpkgs_locked)
                  for lib in REQUIRED_C_LIBS.get(name, ())]
        refused = [c["lib"] for c in c_libs
                   if c["status"] == STATUS_REFUSED]
        missing_libs = [c["lib"] for c in c_libs
                        if c["status"] == STATUS_MISSING_C_LIB]

        compiler = {
            "variant": variant,
            "known": variant in variants if variant else False,
            "ghc_src_locked": ghc_src_locked,
        }
        compiler_ok = compiler["known"] and ghc_src_locked

        gaps: list[str] = []
        if not tarball_ok:
            gaps.append(STATUS_MISSING_TARBALL)
        if missing_libs:
            gaps.append(STATUS_MISSING_C_LIB)
        if refused:
            gaps.append(STATUS_REFUSED)
        if not compiler_ok:
            gaps.append(STATUS_MISSING_COMPILER)

        if refused:
            status = STATUS_REFUSED
        elif not tarball_ok:
            status = STATUS_MISSING_TARBALL
        elif missing_libs:
            status = STATUS_MISSING_C_LIB
        elif not compiler_ok:
            status = STATUS_MISSING_COMPILER
        else:
            status = STATUS_READY

        app_reports.append({
            "name": name,
            "version": version,
            "in_flagship_status": entry is not None,
            "flagship_status": entry.get("status") if entry else None,
            "status": status,
            "gaps": gaps,
            "tarball": {
                "pinned": tarball_ok,
                "stem": stem,
                "url": pin["url"] if pin else None,
                "sha256": pin["sha256"] if pin else None,
            },
            "required_c_libs": c_libs,
            "compiler": compiler,
        })

    by_status: dict[str, int] = {}
    for r in app_reports:
        by_status[r["status"]] = by_status.get(r["status"], 0) + 1
    return {
        "schema": SCHEMA,
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "wave": "2",
        "invariants": ["INV-FFI-004", "INV-TEST-004"],
        "variant": variant,
        "inputs": inputs,
        "flake": {
            "nixpkgs_locked": nixpkgs_locked,
            "nixpkgs_rev": locked.get("rev"),
            "ghc_src_locked": ghc_src_locked,
            "locked_inputs": sorted(nodes),
        },
        "apps": app_reports,
        "summary": {
            "total": len(app_reports),
            "ready": by_status.get(STATUS_READY, 0),
            "by_status": dict(sorted(by_status.items())),
        },
    }


def plan_json(root: Path, apps: list[str], variant: str | None,
              json_out: Path | None) -> dict:
    return {
        "schema": SCHEMA,
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "mode": "dry-run",
        "wave": "2",
        "root": str(root),
        "inputs_checked": list(INPUT_FILES),
        "extra_evidence_when_present": list(EXTRA_EVIDENCE_FILES),
        "apps": apps,
        "variant": variant,
        "would_write": str(json_out) if json_out else None,
        "writes": [],
        "note": "dry-run: no files written; flagship-apps-status.json "
                "is read-only evidence, never mutated",
    }


def _parse_apps(values: list[str] | None) -> list[str]:
    if not values:
        return list(WAVE2_APPS)
    apps: list[str] = []
    for v in values:
        for part in v.split(","):
            part = part.strip()
            if part and part not in apps:
                apps.append(part)
    unknown = [a for a in apps if a not in WAVE2_APPS]
    if unknown:
        raise ValueError(
            f"unknown Wave 2 app(s): {unknown}; known: {list(WAVE2_APPS)}")
    return apps


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(
        description="Flagships Wave 2 offline Nix/tarball preflight")
    mode = ap.add_mutually_exclusive_group()
    mode.add_argument("--dry-run", action="store_true",
                      help="print the plan as JSON; write nothing")
    mode.add_argument("--check", action="store_true",
                      help="run the preflight (default)")
    ap.add_argument("--app", action="append", default=None,
                    metavar="NAME",
                    help="Wave 2 app (repeatable, comma-separated ok); "
                         "default: all six")
    ap.add_argument("--variant", default=None,
                    help="compiler variant key from "
                         "scripts/compiler_variants.py")
    ap.add_argument("--json-out", default=None,
                    help="write the preflight JSON here (--check only)")
    ap.add_argument("--strict", action="store_true",
                    help="exit 1 unless every selected app is ready")
    ap.add_argument("--root", default=None,
                    help="repository root (default: parent of scripts/)")
    args = ap.parse_args(argv)

    root = Path(args.root).resolve() if args.root else \
        Path(__file__).resolve().parents[1]
    json_out = Path(args.json_out) if args.json_out else None
    if json_out is not None:
        resolved = json_out if json_out.is_absolute() else root / json_out
        if resolved.resolve() == (root / "docs" / "reports" /
                                  "flagship-apps-status.json").resolve():
            print("refusing to overwrite "
                  "docs/reports/flagship-apps-status.json", file=sys.stderr)
            return 2
    try:
        apps = _parse_apps(args.app)
        if args.dry_run:
            print(json.dumps(plan_json(root, apps, args.variant,
                                       json_out),
                             indent=2, sort_keys=True))
            return 0
        report = build_preflight(root, apps, args.variant)
    except (ValueError, json.JSONDecodeError, OSError) as exc:
        print(f"preflight failed closed: {exc}", file=sys.stderr)
        return 2
    if json_out is not None:
        dest = json_out if json_out.is_absolute() else root / json_out
        dest.parent.mkdir(parents=True, exist_ok=True)
        dest.write_text(json.dumps(report, indent=2, sort_keys=True) + "\n",
                        encoding="utf-8")
    print(json.dumps(report, indent=2, sort_keys=True))
    if args.strict and report["summary"]["ready"] != report["summary"]["total"]:
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
