#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""AC4 re-run: N=3 clean builds across 3 DISTINCT absolute checkout paths."""
import hashlib, shutil, subprocess, sys, tempfile
from pathlib import Path

REPO = Path("/Users/angerman/Projects/zw3rk/jvm-ghc")
rows = []
with tempfile.TemporaryDirectory() as td:
    base = Path(td)
    for i in (1, 2, 3):
        # A DISTINCT absolute path per run, each a clean copy.
        root = base / f"checkout-{i}" / "nested" / f"d{i}"
        (root / "corpus").mkdir(parents=True)
        (root / "dumps").mkdir(parents=True)
        for f in (REPO / "oracle/0002/corpus").glob("*.hs"):
            shutil.copy2(f, root / "corpus" / f.name)
        for f in (REPO / "patches/ghc/corpus/observed").glob("*-stg.txt"):
            shutil.copy2(f, root / "dumps" / f.name)
        out = root / "adapter.bundle"
        p = subprocess.run(
            [sys.executable, str(REPO / "patches/ghc/adapter/bundle.py"), "build",
             "--corpus", str(root / "corpus"), "--dumps", str(root / "dumps"),
             "--out", str(out)],
            capture_output=True, text=True)
        blob = out.read_bytes() if out.exists() else b""
        rows.append({
            "run": i, "path": str(root), "exit": p.returncode,
            "hash": hashlib.sha256(blob).hexdigest(),
            "bytes": len(blob),
            "membership_before_hash": "MEMBERSHIP_OK" in p.stdout,
            "no_leak": "NO_LEAK" in p.stdout,
            "status_lines": sum(1 for l in blob.decode().splitlines()
                                if l.startswith("status\t")),
            "stg_lines": sum(1 for l in blob.decode().splitlines()
                             if l.startswith("stg\t")),
        })

paths = {r["path"] for r in rows}
hashes = {r["hash"] for r in rows}
print(f"runs={len(rows)} distinct_paths={len(paths)} distinct_hashes={len(hashes)}")
for r in rows:
    print(f"run{r['run']}\tpath={r['path']}\texit={r['exit']}\thash={r['hash']}"
          f"\tbytes={r['bytes']}\tstatus_lines={r['status_lines']}"
          f"\tstg_lines={r['stg_lines']}"
          f"\tmembership_before_hash={r['membership_before_hash']}"
          f"\tno_leak={r['no_leak']}")
# CONTROL. The freeze document requires a guard against a vacuous pass: a
# comparison that cannot distinguish two different corpora demonstrates
# nothing. One extra checkout gets one extra STG binding -- no new export, no
# new ref, no changed verdict -- so ONLY the body differs.
with tempfile.TemporaryDirectory() as td:
    root = Path(td) / "control"
    (root / "corpus").mkdir(parents=True)
    (root / "dumps").mkdir(parents=True)
    for f in (REPO / "oracle/0002/corpus").glob("*.hs"):
        shutil.copy2(f, root / "corpus" / f.name)
    for f in (REPO / "patches/ghc/corpus/observed").glob("*-stg.txt"):
        shutil.copy2(f, root / "dumps" / f.name)
    d = root / "dumps" / "C1Prim-stg.txt"
    d.write_text(d.read_text() + "C1Prim.extraLocal = \\r [d] +## [d d];\n")
    out = root / "adapter.bundle"
    pc = subprocess.run(
        [sys.executable, str(REPO / "patches/ghc/adapter/bundle.py"), "build",
         "--corpus", str(root / "corpus"), "--dumps", str(root / "dumps"),
         "--out", str(out)], capture_output=True, text=True)
    ctl = hashlib.sha256(out.read_bytes()).hexdigest() if out.exists() else ""
control_differs = ctl not in hashes and pc.returncode == 0
print(f"control\tone_extra_stg_binding\texit={pc.returncode}\thash={ctl}"
      f"\tdiffers_from_baseline={control_differs}")

ok = (control_differs and len(rows) == 3 and len(paths) == 3 and len(hashes) == 1
      and all(r["exit"] == 0 and r["bytes"] > 0 and r["status_lines"] == 7
              and r["stg_lines"] == 7 for r in rows))
print("AC4:", "byte-identical across 3 builds at 3 distinct paths" if ok else "FAILED")
sys.exit(0 if ok else 2)
