#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""New-dir default-store path_info_ok. Does not touch 047 or 051."""
from __future__ import annotations

import json
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
sys.path.insert(0, str(ROOT / "scripts"))
import nix_realization_evaluate as nre  # noqa: E402

EXPECTED = "/nix/store/frvy7jwa85z98nyr8hn28nzqxpbchf39-ghc-jvm-native-oracle-9.14"
HERE = Path(__file__).resolve().parent
calls: list[list[str]] = []
cap: dict[str, object] = {}


def run(argv, **kwargs):
    argv_list = list(argv)
    calls.append(argv_list)
    proc = subprocess.run(argv, **kwargs)
    cap["argv"] = argv_list
    cap["returncode"] = int(proc.returncode)
    cap["stdout"] = proc.stdout if proc.stdout is not None else ""
    cap["stderr"] = proc.stderr if proc.stderr is not None else ""
    return proc


def main() -> int:
    ok, err = nre.path_info_ok(EXPECTED, run=run)
    rec = {
        "kind": "amended-classification-path-info-run",
        "evaluator": "scripts/nix_realization_evaluate.py",
        "function": "path_info_ok",
        "expected_out": EXPECTED,
        "calls": calls,
        "argv": cap.get("argv"),
        "returncode": cap.get("returncode"),
        "stdout": cap.get("stdout"),
        "stderr": cap.get("stderr"),
        "path_info_ok": ok,
        "path_info_err": err,
        "legacy_not_called": all(
            list(c[:4]) != ["nix", "path-info", "--store", "local"] for c in calls
        ),
        "nix_build": False,
        "same_drv_check": False,
        "did_not_use_051": True,
    }
    (HERE / "run-record.json").write_text(
        json.dumps(rec, indent=2, sort_keys=True) + "\n", encoding="utf-8"
    )
    (HERE / "stdout.txt").write_text(str(cap.get("stdout") or ""), encoding="utf-8")
    (HERE / "stderr.txt").write_text(str(cap.get("stderr") or ""), encoding="utf-8")
    (HERE / "exit.txt").write_text(str(cap.get("returncode")) + "\n", encoding="utf-8")
    print(json.dumps({"path_info_ok": ok, "returncode": cap.get("returncode")}))
    return 0 if ok else 1


if __name__ == "__main__":
    raise SystemExit(main())
