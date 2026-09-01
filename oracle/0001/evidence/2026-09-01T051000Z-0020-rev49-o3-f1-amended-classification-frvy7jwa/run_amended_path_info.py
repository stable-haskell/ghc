#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""One-shot default-store path_info_ok via reusable evaluator.

Does not edit raw 047. Does not nix-build. Does not same-drv --check.
Does not call legacy --store local.
"""
from __future__ import annotations

import json
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
SCRIPTS = ROOT / "scripts"
sys.path.insert(0, str(SCRIPTS))
import nix_realization_evaluate as nre  # noqa: E402

EXPECTED = "/nix/store/frvy7jwa85z98nyr8hn28nzqxpbchf39-ghc-jvm-native-oracle-9.14"
HERE = Path(__file__).resolve().parent

calls: list[list[str]] = []
captured: dict[str, object] = {}


def run(argv, **kwargs):
    argv_list = list(argv)
    calls.append(argv_list)
    proc = subprocess.run(argv, **kwargs)
    captured["argv"] = argv_list
    captured["returncode"] = int(proc.returncode)
    captured["stdout"] = proc.stdout if proc.stdout is not None else ""
    captured["stderr"] = proc.stderr if proc.stderr is not None else ""
    return proc


def main() -> int:
    ok, err = nre.path_info_ok(EXPECTED, run=run)
    record = {
        "kind": "amended-classification-path-info-run",
        "evaluator": "scripts/nix_realization_evaluate.py",
        "function": "path_info_ok",
        "expected_out": EXPECTED,
        "calls": calls,
        "argv": captured.get("argv"),
        "returncode": captured.get("returncode"),
        "stdout": captured.get("stdout"),
        "stderr": captured.get("stderr"),
        "path_info_ok": ok,
        "path_info_err": err,
        "legacy_not_called": all(
            list(c[:4]) != ["nix", "path-info", "--store", "local"] for c in calls
        ),
        "nix_build": False,
        "same_drv_check": False,
    }
    (HERE / "run-record.json").write_text(
        json.dumps(record, indent=2, sort_keys=True) + "\n", encoding="utf-8"
    )
    (HERE / "stdout.txt").write_text(str(captured.get("stdout") or ""), encoding="utf-8")
    (HERE / "stderr.txt").write_text(str(captured.get("stderr") or ""), encoding="utf-8")
    (HERE / "exit.txt").write_text(str(captured.get("returncode")) + "\n", encoding="utf-8")
    print(json.dumps({"path_info_ok": ok, "returncode": captured.get("returncode")}))
    return 0 if ok else 1


if __name__ == "__main__":
    raise SystemExit(main())
