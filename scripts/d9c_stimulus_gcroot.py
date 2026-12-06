#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Explicit realise+root for the pinned D9c attribution-probe stimulus.drv.

GATE-NOTE attempt 5 / WAVE0-CLOSE SG-5: the stimulus .drv was GC-collected
with CHECK_OUT. Gates stay offline; this target alone may use the network
to re-instantiate the flake drv, then roots it under .gcroots/.

Does not run as a check-report leaf. Do not weaken d9c tests to hide absence.
"""
from __future__ import annotations

import json
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
GCROOT = ROOT / ".gcroots" / "d9c-attribution-probe-stimulus"

# Note [B3 stimulus single pass]: nix argv vectors are module constants so
# each helper builds its command in one list construction with no repeated
# literal reassembly; contract I/O is a single read per call.
_NIX_EVAL_ARGV = ("nix", "eval", "--raw",
                 ".#d9c-attribution-probe-stimulus.drvPath")
_NIX_BUILD_ARGV_PREFIX = ("nix", "--extra-experimental-features",
                          "nix-command", "build", "--out-link")
_NIX_STORE_ROOTS_ARGV_PREFIX = ("nix-store", "-q", "--roots")
CONTRACT = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-contract-v3"
    / "probe-contract.json"
)


def pinned_drv() -> str:
    data = json.loads(CONTRACT.read_text(encoding="utf-8"))
    path = data["stimulus_derivation"]["pinned_drv_path"]
    if not isinstance(path, str) or not path.endswith(".drv"):
        raise SystemExit(f"bad pinned_drv_path: {path!r}")
    return path


def ensure_drv_in_store(drv: str) -> None:
    if Path(drv).is_file():
        print(f"stimulus: already present {drv}")
        return
    print(f"stimulus: missing {drv}; evaluating flake (network may be used)")
    # Recreate the .drv via flake eval; may substitute/build fixed-output deps.
    proc = subprocess.run(
        list(_NIX_EVAL_ARGV),
        cwd=ROOT,
        capture_output=True,
        text=True,
    )
    if proc.returncode != 0:
        raise SystemExit(
            "nix eval .#d9c-attribution-probe-stimulus.drvPath failed:\n"
            + (proc.stderr or proc.stdout or "")
        )
    got = proc.stdout.strip()
    if got != drv:
        raise SystemExit(f"flake drvPath {got!r} != contract pin {drv!r}")
    if not Path(drv).is_file():
        raise SystemExit(f"after eval, still missing {drv}")
    print(f"stimulus: re-instantiated {drv}")


def root_drv(drv: str) -> None:
    GCROOT.parent.mkdir(parents=True, exist_ok=True)
    # Root the .drv path itself (not the 45s sleep output). nix build --out-link
    # on a .drv installable registers an indirect GC root at the link.
    proc = subprocess.run(
        [
            *_NIX_BUILD_ARGV_PREFIX,
            str(GCROOT),
            drv,
        ],
        cwd=ROOT,
        capture_output=True,
        text=True,
    )
    if proc.returncode != 0:
        raise SystemExit(
            "nix build --out-link root failed:\n" + (proc.stderr or proc.stdout or "")
        )
    if not GCROOT.exists():
        raise SystemExit(f"gcroot missing after build: {GCROOT}")
    target = GCROOT.resolve()
    print(f"stimulus: rooted {GCROOT} -> {target}")
    roots = subprocess.run(
        [*_NIX_STORE_ROOTS_ARGV_PREFIX, drv],
        capture_output=True,
        text=True,
    )
    print("stimulus: nix-store --roots:")
    print(roots.stdout or roots.stderr or "(none)")


def main() -> int:
    drv = pinned_drv()
    ensure_drv_in_store(drv)
    root_drv(drv)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
