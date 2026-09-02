#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Supervised first realization of the C3-HOST-LINK derivation.

Rule 14 envelope: offline, --max-jobs 1, --cores 4, no --rebuild, no
--check, 14400 s wall cap, 3600 s no-output cap, process-group cleanup.
Builds by drv path; performs no flake evaluation at launch. Success is
evaluated with scripts/nix_realization_evaluate.py::path_info_ok on the
default store, never `nix path-info --store local`, which fails on this
multi-user host with a big-lock permission error and has previously
recorded false negatives on successful builds.
"""
from __future__ import annotations

import json, os, signal, subprocess, sys, time
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[3]
sys.path.insert(0, str(ROOT / "scripts"))

DRV = "/nix/store/y3gbgndn884r1f563wvzqjhyj58l660j-ghc-jvm-native-oracle-9.14.drv"
EXPECTED_OUT = "/nix/store/yazzhana403rr18mkgi5939d83d2mjrr-ghc-jvm-native-oracle-9.14"
OUT_LINK = ROOT / ".cache/native-ghc-c3-host-link-first-realization"
WALL_CAP, NO_OUTPUT_CAP = 14400, 3600
GATE = HERE / "AUTHORIZED"
LOG = HERE / "nix-build.stderr.log"
WRAP = HERE / "wrapper.log"

ARGV = ["nix", "build", DRV + "^out", "-L", "--max-jobs", "1", "--cores", "4",
        "--offline", "--option", "substitute", "false", "--out-link", str(OUT_LINK)]


def w(msg: str) -> None:
    line = f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} {msg}"
    with WRAP.open("a", encoding="utf-8") as f:
        f.write(line + "\n")
    print(line, flush=True)


def main() -> int:
    if not GATE.is_file():
        print("refused: no AUTHORIZED", file=sys.stderr)
        return 2
    for bad in ("--rebuild", "--check"):
        if bad in ARGV:
            print(f"refused: {bad}", file=sys.stderr)
            return 2
    if not Path(DRV).is_file():
        print(f"refused: drv missing {DRV}", file=sys.stderr)
        return 2
    if Path(EXPECTED_OUT).exists():
        print(f"refused: out already exists {EXPECTED_OUT}", file=sys.stderr)
        return 2

    w(f"c3-host-link-first-realization drv={DRV} out={EXPECTED_OUT} "
      f"wall={WALL_CAP}s no_output={NO_OUTPUT_CAP}s argv={' '.join(ARGV)}")
    started = time.monotonic()
    with LOG.open("wb") as logf:
        proc = subprocess.Popen(ARGV, stdout=logf, stderr=subprocess.STDOUT,
                                cwd=str(ROOT), start_new_session=True)
        w(f"child_started pid={proc.pid} pgid={os.getpgid(proc.pid)}")
        last_size, last_growth, stop = -1, time.monotonic(), None
        while proc.poll() is None:
            time.sleep(15)
            size = LOG.stat().st_size if LOG.exists() else 0
            now = time.monotonic()
            if size != last_size:
                last_size, last_growth = size, now
            if now - started > WALL_CAP:
                stop = "wall_cap"
            elif now - last_growth > NO_OUTPUT_CAP:
                stop = "no_output_cap"
            if stop:
                w(f"killing pgid on {stop}")
                try:
                    os.killpg(os.getpgid(proc.pid), signal.SIGTERM)
                    time.sleep(10)
                    os.killpg(os.getpgid(proc.pid), signal.SIGKILL)
                except ProcessLookupError:
                    pass
                break
            if int(now - started) % 60 < 15:
                w(f"heartbeat wall={int(now-started)}s log_bytes={size}")
        rc = proc.wait()

    from nix_realization_evaluate import path_info_ok  # noqa: E402
    # 2026-09-02T110000Z: path_info_ok declares `run` keyword-only with no
    # default (scripts/nix_realization_evaluate.py:48). The original call here
    # omitted it and raised TypeError AFTER the build, so this run's
    # outcome.json was written manually from the same queries. Fixed for reuse;
    # this edit did not affect the 100000Z realization, which had already run.
    ok, detail = (path_info_ok(EXPECTED_OUT, run=subprocess.run)
                  if Path(EXPECTED_OUT).exists() else (False, "out absent"))
    bin_ghc = Path(EXPECTED_OUT) / "bin" / "ghc"
    outcome = {
        "schema_version": 1,
        "kind": "c3-host-link-first-realization-outcome",
        "drv": DRV, "expected_out": EXPECTED_OUT,
        "nix_exit": rc, "stop_reason": stop,
        "wall_seconds": time.monotonic() - started,
        "expected_out_exists": Path(EXPECTED_OUT).exists(),
        "path_info_ok": bool(ok), "path_info_detail": str(detail),
        "path_info_probe": "nix_realization_evaluate.path_info_ok (default store)",
        "bin_ghc_ok": bin_ghc.is_file(),
        "out_link_target": os.readlink(OUT_LINK) if OUT_LINK.is_symlink() else None,
        "valid_realization": rc == 0 and bool(ok) and bin_ghc.is_file(),
        "ac6": False, "push": False,
    }
    (HERE / "outcome.json").write_text(json.dumps(outcome, indent=2) + "\n", encoding="utf-8")
    w(f"done exit={rc} stop={stop} path_info_ok={ok} bin_ghc_ok={bin_ghc.is_file()} "
      f"valid={outcome['valid_realization']} wall={outcome['wall_seconds']:.1f}s")
    return 0 if outcome["valid_realization"] else 1


if __name__ == "__main__":
    sys.exit(main())
