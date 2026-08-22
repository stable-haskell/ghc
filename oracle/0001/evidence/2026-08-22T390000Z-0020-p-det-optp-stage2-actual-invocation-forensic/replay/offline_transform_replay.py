#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Offline transform replay against m75zq7di helper (read-only store paths).

Does not mutate incomplete out. Does not edit live nix/.
"""
from __future__ import annotations

import importlib.util
import json
import shutil
import sys
import tempfile
from pathlib import Path

EV = Path(__file__).resolve().parents[1]
HELPER = EV / "captured/m75zq7di/optp_out_stable.py"
MACROS_STORE = Path(
    "/nix/store/m75zq7di4p56mpp1dbcn3r0sphp0qqck-ghc-jvm-native-oracle-9.14"
    "/stage2/build/host/aarch64-apple-darwin/hp2ps-0.1-hp2ps/build/hp2ps/autogen/cabal_macros.h"
)


def load():
    spec = importlib.util.spec_from_file_location("optp_forensic", HELPER)
    if spec is None or spec.loader is None:
        raise SystemExit("helper missing")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def run_case(mod, name: str, argv: list[str], out: str, cwd: str) -> dict:
    expanded = mod.expand_response(argv)
    probe = mod.is_configure_optp_only_probe(expanded, out)
    try:
        mod.transform(argv, out, cwd)
        return {"case": name, "result": "transform_ok", "probe": probe, "n": len(expanded)}
    except mod.OptPOutStableError as exc:
        return {
            "case": name,
            "result": "OptPOutStableError",
            "err": str(exc),
            "err_code": mod.error_code(exc),
            "probe": probe,
            "n": len(expanded),
        }


def main() -> int:
    mod = load()
    rows: list[dict] = []

    out_store = str(
        Path(
            "/nix/store/m75zq7di4p56mpp1dbcn3r0sphp0qqck-ghc-jvm-native-oracle-9.14"
        )
    )
    cwd_store = (
        out_store
        + "/stage2/build/host/aarch64-apple-darwin/hp2ps-0.1-hp2ps/build/hp2ps"
    )
    macros_store = str(MACROS_STORE)
    rows.append(
        run_case(
            mod,
            "store_optP_only",
            ["-optP-include", "-optP" + macros_store],
            out_store,
            cwd_store,
        )
    )

    with tempfile.TemporaryDirectory(prefix="optp-forensic-") as td:
        root = Path(td)
        out = root / "out"
        cwd = root / "cwd"
        out.mkdir()
        cwd.mkdir()
        rel = (
            "stage2/build/host/aarch64-apple-darwin/"
            "hp2ps-0.1-hp2ps/build/hp2ps/autogen/cabal_macros.h"
        )
        macros = out / rel
        macros.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(MACROS_STORE, macros)
        base = ["-optP-include", "-optP" + str(macros)]
        extras = {
            "writable_optP_only": [],
            "writable_package_db": [
                "-hide-all-packages",
                "-package-db",
                str(out / "pkgdb"),
            ],
            "writable_ghcversion": ["-ghcversion-file=/tmp/ghcversion.h"],
            "writable_outputdir": ["-outputdir", str(cwd / "tmp")],
            "writable_this_unit": ["-this-unit-id", "hp2ps-0.1-hp2ps-inplace"],
            "writable_stub": ["-stub"],
            "writable_optP_path_only": ["-optP" + str(macros)],
        }
        for name, extra in extras.items():
            rows.append(run_case(mod, name, extra + base, str(out), str(cwd)))

    out_path = EV / "replay/offline_transform_results.json"
    out_path.write_text(json.dumps(rows, indent=2) + "\n", encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
