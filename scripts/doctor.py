#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import json
import shutil
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
GCROOTS = ROOT / ".gcroots"

commands = ["git", "make", "python3", "nix", "grok"]
missing = []
for cmd in commands:
    path = shutil.which(cmd)
    print(f"{cmd:10} {path or 'MISSING'}")
    if path is None:
        missing.append(cmd)
print(f"python     {sys.version.split()[0]}")

# WAVE0-CLOSE SG-5: rooted provenance artefacts the offline gate depends on.
root_checks: list[tuple[str, Path]] = [
    ("CHECK_OUT (wire-19 CA reimport)", GCROOTS / "cache-native-ghc-wire-19-check"),
    ("d9c stimulus.drv", GCROOTS / "d9c-attribution-probe-stimulus"),
    ("devShell aarch64-darwin", GCROOTS / "devShell-aarch64-darwin"),
]
root_missing: list[str] = []
for label, link in root_checks:
    if not link.is_symlink() and not link.exists():
        print(f"gcroot     MISSING {label}: {link}")
        root_missing.append(label)
        continue
    target = link.resolve() if link.exists() else None
    ok = target is not None and target.exists()
    print(f"gcroot     {'OK' if ok else 'DANGLING'} {label} -> {target}")
    if not ok:
        root_missing.append(label)

# Contract pin must match the rooted stimulus.drv basename when present.
contract_path = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-contract-v3"
    / "probe-contract.json"
)
if contract_path.is_file():
    stim = json.loads(contract_path.read_text(encoding="utf-8"))["stimulus_derivation"][
        "pinned_drv_path"
    ]
    print(f"stimulus   pin {stim}")
    if not Path(stim).is_file():
        print("stimulus   MISSING pinned .drv in store")
        root_missing.append("pinned stimulus.drv store path")

if missing or root_missing:
    if missing:
        print(
            "\nGoal 0000 must provision or document missing commands through "
            "Nix/tooling; no global install shortcut is authorized."
        )
    if root_missing:
        print(
            "\ndoctor: missing/dangling gcroots or stimulus pin — "
            "re-realise and root before relying on offline gates: "
            + ", ".join(root_missing)
        )
    sys.exit(1)
print("\nBootstrap command discovery passed; Goal 0000 must still pin and verify exact versions.")
print("doctor: required gcroots and stimulus pin present.")
