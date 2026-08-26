#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pre-launch immutable baseline capture for Rev47 same-drv check-rebuild."""
from __future__ import annotations

import hashlib
import json
import os
import re
import subprocess
import sys
import time
from collections import Counter
from pathlib import Path

EV = Path(__file__).resolve().parent
ROOT = EV.parents[3]
BASELINE = Path(
    "/nix/store/rrrvffhfj1mcdsxc4bbnaz6d5p4h3l0w-ghc-jvm-native-oracle-9.14"
)
DRV = Path(
    "/nix/store/4q5aj1ps08fs65r8pgq6d52lf8jsgjzc-ghc-jvm-native-oracle-9.14.drv"
)
GHC = BASELINE / "bin/ghc"


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def walk_rel(root: Path) -> dict[str, Path]:
    out: dict[str, Path] = {}
    for dirpath, dirnames, filenames in os.walk(root, followlinks=False):
        dirnames.sort()
        rel_dir = Path(dirpath).relative_to(root).as_posix()
        for name in sorted(filenames):
            p = Path(dirpath) / name
            rel = name if rel_dir == "." else f"{rel_dir}/{name}"
            out[rel] = p
    return out


def otool_uuid(path: Path) -> str | None:
    try:
        out = subprocess.check_output(["otool", "-l", str(path)], stderr=subprocess.DEVNULL)
    except (OSError, subprocess.CalledProcessError):
        return None
    text = out.decode("latin1", "replace")
    m = re.search(r"cmd LC_UUID.*?uuid\s+([0-9A-Fa-f-]+)", text, re.S)
    return m.group(1) if m else None


def codesign_cdhash(path: Path) -> str | None:
    try:
        proc = subprocess.run(
            ["codesign", "-d", "-vvv", str(path)],
            capture_output=True,
            text=True,
            check=False,
        )
    except OSError:
        return None
    blob = (proc.stdout or "") + (proc.stderr or "")
    m = re.search(r"CDHash=([0-9a-f]+)", blob)
    return m.group(1) if m else None


def parse_iface_fields(text: str) -> dict[str, str]:
    fields: dict[str, str] = {}
    for key in (
        "interface hash",
        "ABI hash",
        "flags fingerprint",
        "opt_hash",
        "hpc_hash",
        "orphan hash",
    ):
        m = re.search(rf"^{re.escape(key)}:\s*(.+)$", text, re.M)
        if m:
            fields[key] = m.group(1).strip()
    return fields


def show_iface(hi: Path) -> str:
    proc = subprocess.run(
        [str(GHC), "--show-iface", str(hi)],
        capture_output=True,
        text=True,
        check=False,
    )
    return (proc.stdout or "") + (proc.stderr or "")


def main() -> int:
    if not BASELINE.is_dir():
        print("missing baseline out", BASELINE, file=sys.stderr)
        return 2
    if subprocess.run(["nix-store", "--check-validity", str(BASELINE)]).returncode != 0:
        print("baseline not valid", file=sys.stderr)
        return 2

    started = time.time()
    nix_hash = subprocess.check_output(
        ["nix-store", "-q", "--hash", str(BASELINE)], text=True
    ).strip()
    ghc_sha = sha256_file(GHC)
    macho = {
        "path": str(GHC),
        "sha256": ghc_sha,
        "byte_len": GHC.stat().st_size,
        "lc_uuid": otool_uuid(GHC),
        "cdhash": codesign_cdhash(GHC),
    }
    (EV / "baseline" / "mach-o-ghc.json").write_text(
        json.dumps(
            {
                "schema_version": 1,
                "kind": "host-measurement",
                "not_an_oracle": True,
                "recorded_at_utc": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
                **macho,
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )

    print("walking tree...", flush=True)
    rel_map = walk_rel(BASELINE)
    tree_hashes: dict[str, str] = {}
    for i, (rel, path) in enumerate(rel_map.items()):
        if path.is_symlink():
            tree_hashes[rel] = f"symlink:{os.readlink(path)}"
        elif path.is_file():
            tree_hashes[rel] = sha256_file(path)
        if i and i % 2000 == 0:
            print(f"  hashed {i}/{len(rel_map)}", flush=True)
    tree_doc = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "out": str(BASELINE),
        "file_count": len(rel_map),
        "content_hashes": tree_hashes,
    }
    (EV / "baseline" / "tree-inventory.json").write_text(
        json.dumps(tree_doc, indent=2) + "\n", encoding="utf-8"
    )

    hi_paths = sorted(rel for rel in rel_map if rel.endswith(".hi"))
    print(f"parsing {len(hi_paths)} .hi via --show-iface...", flush=True)
    hi_inv: dict[str, dict] = {}
    flags_fp = 0
    abi_src = 0
    parse_fail = 0
    for i, rel in enumerate(hi_paths):
        text = show_iface(rel_map[rel])
        if "interface hash" not in text:
            parse_fail += 1
            hi_inv[rel] = {"parse_ok": False, "error_head": text[:200]}
            continue
        fields = parse_iface_fields(text)
        hi_inv[rel] = {"parse_ok": True, **fields}
        if fields.get("flags fingerprint"):
            flags_fp += 1
        if fields.get("ABI hash"):
            abi_src += 1
        if i and i % 500 == 0:
            print(f"  hi {i}/{len(hi_paths)}", flush=True)

    hi_doc = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "out": str(BASELINE),
        "hi_count": len(hi_paths),
        "parse_ok": len(hi_paths) - parse_fail,
        "parse_fail": parse_fail,
        "flags_fingerprint_nonempty": flags_fp,
        "abi_hash_nonempty": abi_src,
        "entries": hi_inv,
    }
    (EV / "baseline" / "hi-inventory.json").write_text(
        json.dumps(hi_doc, indent=2) + "\n", encoding="utf-8"
    )

    summary = {
        "schema_version": 1,
        "kind": "host-measurement",
        "not_an_oracle": True,
        "recorded_at_utc": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
        "head": "084ffc0",
        "drv": str(DRV),
        "baseline_out": str(BASELINE),
        "nix_output_hash": nix_hash,
        "binary_sha256_ghc": ghc_sha,
        "nix_store_valid": True,
        "gc_root": ".cache/native-ghc-standing-auth-rev47-first",
        "file_count": len(rel_map),
        "hi_count": len(hi_paths),
        "hi_parse_ok": len(hi_paths) - parse_fail,
        "mach_o": macho,
        "wall_seconds": round(time.time() - started, 1),
        "authorizing_review": (
            "2026-08-26T163500Z-0020-rev47-first-realization-success-adversarial-review"
        ),
        "not_wire_20": True,
    }
    (EV / "baseline.json").write_text(
        json.dumps(summary, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps(summary, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
