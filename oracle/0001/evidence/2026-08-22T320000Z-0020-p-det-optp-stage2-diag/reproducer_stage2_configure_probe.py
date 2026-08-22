#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-DIAG deterministic probe.

(a) Temp cwd + fake $out with cabal_macros.h; invoke proposed helper
    with --real-ghc=/bin/true (or a tiny script) and fail-closed user
    argv (-optP-include -optP$OUT/cabal_macros.h, no source).
(b) If incomplete-out wrap ghc exists, probe Cabal-like queries and a
    -c + -optP compile. Capture stderr under EV/captured/.

Does not edit live nix/ or rebuild native-ghc.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
EV = Path(__file__).resolve().parent
PROPOSED = EV / "proposed_optp_out_stable.py"
CAPTURED = EV / "captured"
OUT = Path(
    "/nix/store/izarymsgik0v7f5jgnkbvc7n04gy5ism-ghc-jvm-native-oracle-9.14"
)
WRAP_GHC = OUT / "e4-host-ghc" / "bin" / "ghc"
STAGE2_MACROS = (
    OUT
    / "stage2"
    / "build"
    / "host"
    / "aarch64-apple-darwin"
    / "hp2ps-0.1-hp2ps"
    / "build"
    / "hp2ps"
    / "autogen"
    / "cabal_macros.h"
)


def _write(path: Path, text: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")


def _run(cmd: list[str], cwd: Path, env: dict[str, str] | None = None) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(cwd),
        env=env,
        capture_output=True,
        text=True,
    )


def probe_proposed_fail_closed() -> dict[str, object]:
    """Prove proposed emits OptPArgvShape with err=no-primary-source."""
    CAPTURED.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix="p-det-optp-stage2-diag-") as td:
        root = Path(td)
        out = root / "out"
        cwd = root / "cwd"
        out.mkdir()
        cwd.mkdir()
        macros = out / "cabal_macros.h"
        macros.write_bytes(b"#define X 1\n")
        real = Path("/bin/true")
        if not real.is_file():
            real = cwd / "fake-true"
            real.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            real.chmod(0o755)
        argv = [
            sys.executable,
            str(PROPOSED),
            "--real-ghc",
            str(real),
            "--out",
            str(out),
            "--",
            "-optP-include",
            "-optP" + str(macros),
        ]
        proc = _run(argv, cwd)
        stderr_path = CAPTURED / "proposed-fail-closed.stderr.txt"
        stdout_path = CAPTURED / "proposed-fail-closed.stdout.txt"
        _write(stderr_path, proc.stderr)
        _write(stdout_path, proc.stdout)
        shape = [
            ln
            for ln in proc.stderr.splitlines()
            if ln.startswith("OptPArgvShape")
        ]
        err_codes = []
        for ln in shape:
            for part in ln.split():
                if part.startswith("err="):
                    err_codes.append(part[4:])
        return {
            "rc": proc.returncode,
            "stderr_path": str(stderr_path.relative_to(EV)),
            "has_banner": "OptPOutStableError" in proc.stderr,
            "shape_lines": shape,
            "err_codes": err_codes,
            "argv_shape_ok": any(
                "err=no-primary-source" in ln for ln in shape
            ),
        }


def probe_wrap() -> dict[str, object]:
    """Cabal-like probes against incomplete-out wrap ghc if present."""
    result: dict[str, object] = {
        "wrap_exists": WRAP_GHC.is_file(),
        "wrap_realpath": str(WRAP_GHC.resolve()) if WRAP_GHC.exists() else None,
        "probes": [],
        "recovered_err_codes": [],
    }
    if not WRAP_GHC.is_file():
        _write(
            CAPTURED / "wrap-probe-summary.txt",
            "WRAP_MISSING\n",
        )
        return result

    with tempfile.TemporaryDirectory(prefix="p-det-optp-wrap-") as td:
        cwd = Path(td)
        tiny_c = cwd / "tiny.c"
        tiny_c.write_text("int main(void){return 0;}\n", encoding="utf-8")
        macros = STAGE2_MACROS if STAGE2_MACROS.is_file() else (cwd / "cabal_macros.h")
        if not STAGE2_MACROS.is_file():
            macros.write_bytes(b"#define X 1\n")

        probes: list[tuple[str, list[str]]] = [
            ("numeric-version", [str(WRAP_GHC), "--numeric-version"]),
            ("print-libdir", [str(WRAP_GHC), "--print-libdir"]),
            ("abi-hash", [str(WRAP_GHC), "--abi-hash"]),
            (
                "c-optP-no-source-extra",
                [
                    str(WRAP_GHC),
                    "-optP-include",
                    "-optP" + str(macros),
                ],
            ),
            (
                "c-compile-optP",
                [
                    str(WRAP_GHC),
                    "-c",
                    str(tiny_c),
                    "-optP-include",
                    "-optP" + str(macros),
                ],
            ),
        ]
        recovered: list[str] = []
        for name, cmd in probes:
            proc = _run(cmd, cwd)
            err_path = CAPTURED / f"wrap-{name}.stderr.txt"
            out_path = CAPTURED / f"wrap-{name}.stdout.txt"
            _write(err_path, proc.stderr)
            _write(out_path, proc.stdout)
            errs = []
            for ln in proc.stderr.splitlines():
                if ln.startswith("OptPArgvShape"):
                    for part in ln.split():
                        if part.startswith("err="):
                            errs.append(part[4:])
                            recovered.append(part[4:])
            result["probes"].append(
                {
                    "name": name,
                    "rc": proc.returncode,
                    "has_banner": "OptPOutStableError" in proc.stderr,
                    "has_shape": "OptPArgvShape" in proc.stderr,
                    "err_codes": errs,
                    "stderr": str(err_path.relative_to(EV)),
                }
            )
        result["recovered_err_codes"] = recovered
        lines = [
            f"wrap={WRAP_GHC}",
            f"recovered_err_codes={recovered!r}",
            f"recovered_any={bool(recovered)}",
        ]
        for p in result["probes"]:
            assert isinstance(p, dict)
            lines.append(
                f"{p['name']}: rc={p['rc']} banner={p['has_banner']} "
                f"shape={p['has_shape']} err={p['err_codes']!r}"
            )
        _write(CAPTURED / "wrap-probe-summary.txt", "\n".join(lines) + "\n")
    return result


def main() -> int:
    CAPTURED.mkdir(parents=True, exist_ok=True)
    proposed = probe_proposed_fail_closed()
    wrap = probe_wrap()
    summary = CAPTURED / "reproducer-summary.txt"
    lines = [
        f"proposed_rc={proposed['rc']}",
        f"proposed_banner={proposed['has_banner']}",
        f"proposed_argv_shape_ok={proposed['argv_shape_ok']}",
        f"proposed_err_codes={proposed['err_codes']!r}",
        f"proposed_shape_lines={proposed['shape_lines']!r}",
        f"wrap_exists={wrap['wrap_exists']}",
        f"wrap_recovered_err_codes={wrap['recovered_err_codes']!r}",
        f"wrap_recovered_any={bool(wrap['recovered_err_codes'])}",
    ]
    _write(summary, "\n".join(lines) + "\n")
    print("\n".join(lines))
    if not proposed["argv_shape_ok"]:
        print("FAIL: proposed did not emit err=no-primary-source", file=sys.stderr)
        return 1
    if proposed["rc"] != 2:
        print(f"FAIL: proposed rc={proposed['rc']} expected 2", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
