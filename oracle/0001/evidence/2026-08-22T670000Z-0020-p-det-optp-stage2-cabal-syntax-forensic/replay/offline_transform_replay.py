#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Offline transform replay for bql5hykw Cabal-syntax (read-only store paths)."""
from __future__ import annotations

import importlib.util
import json
import re
import subprocess
import sys
from pathlib import Path

EV = Path(__file__).resolve().parents[1]
ROOT = EV.parents[3]
HELPER = ROOT / "nix/optp_out_stable.py"
OUT = Path(
    "/nix/store/bql5hykw1cr93clpsc7gxjv5a6q8ksa1-ghc-jvm-native-oracle-9.14"
)
HOST = OUT / "stage2/build/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
MODULES = EV / "verified/module-list-140.txt"


def load():
    spec = importlib.util.spec_from_file_location("optp_forensic", HELPER)
    if spec is None or spec.loader is None:
        raise SystemExit("helper missing")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def mods() -> list[str]:
    return [ln.strip() for ln in MODULES.read_text().splitlines() if ln.strip()]


def pkgdb_host() -> str:
    lines = subprocess.check_output(["strings", str(HOST / "setup-config")], text=True)
    conf = sorted(
        set(
            ln
            for ln in lines.splitlines()
            if ln.endswith("package.conf.d") and ln.startswith(str(OUT))
        )
    )
    if not conf:
        raise SystemExit("package.conf.d not found")
    return conf[0]


def base_argv(mod_names: list[str], *, xnip: bool) -> list[str]:
    builddir = HOST / "build"
    macros = builddir / "autogen/cabal_macros.h"
    argv = [
        "--make",
        "-fbuilding-cabal-package",
        "-O",
        "-outputdir",
        str(builddir),
        "-odir",
        str(builddir),
        "-hidir",
        str(builddir),
        "-hiedir",
        str(builddir),
        "-stubdir",
        str(builddir),
        "-optP-include",
        "-optP" + str(macros),
        "-this-unit-id",
        "Cabal-syntax-3.17.0.0-inplace",
        "-hide-all-packages",
        "-Wmissing-home-modules",
        "-no-user-package-db",
        "-package-db",
        pkgdb_host(),
        "-package-db",
        str(OUT / "stage2/store/host/aarch64-apple-darwin/lib"),
    ]
    if xnip:
        argv.append("-XNoImplicitPrelude")
    argv.extend(mod_names)
    return argv


def run_case(mod, name: str, argv: list[str]) -> dict:
    out = str(OUT)
    cwd = str(HOST / "build")
    expanded = mod.expand_response(argv)
    row = {
        "case": name,
        "probe_library_make": mod.is_cabal_library_make_optp_probe(expanded, out),
        "leftover": mod.redact_expanded_argv(expanded)[2],
        "expanded_n": len(expanded),
    }
    try:
        mod.transform(argv, out, cwd)
        row["result"] = "transform_ok"
    except mod.OptPOutStableError as exc:
        row["result"] = "OptPOutStableError"
        row["err_code"] = mod.error_code(exc)
        row["err_msg"] = str(exc)
        row["capture_v1"] = mod.argv_shape_line(
            argv, exc, prefix=mod.CAPTURE_PREFIX
        )
    return row


def main() -> int:
    mod = load()
    names = mods()
    rows = [
        run_case(mod, "full_without_xnip", base_argv(names, xnip=False)),
        run_case(mod, "full_with_xnip", base_argv(names, xnip=True)),
        run_case(mod, "head5_with_xnip", base_argv(names[:5], xnip=True)),
    ]
    out_path = EV / "replay/offline_transform_results.json"
    out_path.write_text(json.dumps(rows, indent=2) + "\n", encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
