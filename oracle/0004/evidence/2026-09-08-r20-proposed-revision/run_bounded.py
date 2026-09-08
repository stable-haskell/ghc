#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Bounded verification driver for Goal 0004. UNEXECUTED — no run authorized.

Rewrite of a draft rejected in static review for six defects; see
superseded/driver-REJECTED.md. The corrections are load-bearing:

* the work runs in its OWN session (``start_new_session=True``) and its PGID
  is captured once and REUSED -- never re-derived from a leader that may
  already be gone, which would let KILL miss the group;
* liveness is GROUP MEMBERSHIP, not the leader PID. A leader exiting with
  live descendants is catalogue R01, and this counts members instead;
* the deadline is ``time.monotonic()`` taken BEFORE the export, so archive,
  Nix startup, invocations and cleanup all fall inside it;
* a nonzero invocation status is recorded before anything can abort;
* every sequence is inline -- no missing scripts;
* execution is ``nix develop --offline -c`` with a sanitized environment;
* cleanup proves the group is empty and keeps a failed export for diagnosis.

Usage:  run_bounded.py {A|B|C} <commit> <repo> <outdir>
"""
from __future__ import annotations

import os
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from pathlib import Path

DEADLINE = 2400          # aggregate, from before setup
GRACE = 30               # TERM -> KILL

R06 = "oracle/0004/evidence/2026-09-08-r06-unmeasured/r06-swaptup.patch"
MR = "oracle/0004/evidence/2026-09-08-medium-r-withheld-fix/medium-r.patch"
R06_MODULES = [
    "backend.tests.test_corpus_lower", "backend.tests.test_lower",
    "backend.tests.test_admit", "backend.tests.test_emit",
    "backend.tests.test_execute",
]
MR_MODULES = ["backend.tests.test_sandbox"]
REQUIRED = [
    "patches/ghc/corpus/observed/bundle.txt",
    "patches/ghc/jstg",
    "patches/ghc/adapter",
]
KEEP_ENV = ("PATH", "HOME", "TMPDIR", "LANG", "USER", "LOGNAME", "TERM",
            "NIX_PATH", "NIX_SSL_CERT_FILE", "SSL_CERT_FILE", "JAVA_HOME")


def child_env() -> dict[str, str]:
    """Sanitized: an allowlist, not a denylist."""
    env = {k: v for k, v in os.environ.items()
           if k in KEEP_ENV or k.startswith("LC_")}
    env["PYTHONDONTWRITEBYTECODE"] = "1"
    return env


def group_members(pgid: int) -> list[int]:
    """Every live process in the group, excluding this watcher."""
    out = subprocess.run(["ps", "-axo", "pid=,pgid="],
                         capture_output=True, text=True).stdout
    me = os.getpid()
    live = []
    for line in out.splitlines():
        f = line.split()
        if len(f) == 2 and f[1] == str(pgid) and int(f[0]) != me:
            live.append(int(f[0]))
    return live


def run_invocation(name: str, argv: list[str], cwd: Path, out: Path,
                   deadline_at: float) -> int:
    """One invocation in its own session. Returns its exit status."""
    if time.monotonic() >= deadline_at:
        (out / f"{name}.exit").write_text("deadline-exceeded-before-start\n")
        return 124
    log = (out / f"{name}.log").open("w")
    proc = subprocess.Popen(argv, cwd=str(cwd), stdout=log,
                            stderr=subprocess.STDOUT, env=child_env(),
                            start_new_session=True)
    pgid = os.getpgid(proc.pid)          # captured ONCE, reused below
    (out / f"{name}.pgid").write_text(f"{pgid}\n")
    try:
        while True:
            rc = proc.poll()
            if rc is not None and not group_members(pgid):
                break                     # leader done AND group empty
            if time.monotonic() >= deadline_at:
                (out / "watchdog.status").write_text(
                    f"DEADLINE {DEADLINE}s EXCEEDED during {name}\n")
                os.killpg(pgid, signal.SIGTERM)
                t = time.monotonic()
                while time.monotonic() - t < GRACE and group_members(pgid):
                    time.sleep(1)
                if group_members(pgid):
                    os.killpg(pgid, signal.SIGKILL)   # preserved pgid
                (out / f"{name}.exit").write_text("cancelled-by-timer\n")
                return 124
            time.sleep(2)
        rc = proc.wait()
    finally:
        log.close()
    (out / f"{name}.exit").write_text(f"{rc}\n")      # recorded before any abort
    return rc


def main() -> int:
    seq, commit, repo, outdir = sys.argv[1], sys.argv[2], sys.argv[3], sys.argv[4]
    out = Path(outdir).resolve()
    out.mkdir(parents=True, exist_ok=True)
    t0 = time.monotonic()                 # BEFORE setup
    deadline_at = t0 + DEADLINE

    export = Path(tempfile.mkdtemp(prefix="export.", dir=str(out)))
    tar = subprocess.run(f"git -C {repo} archive {commit} | tar -x -C {export}",
                         shell=True, capture_output=True, text=True)
    if tar.returncode != 0:
        (out / "export.fail").write_text(tar.stderr)
        return 2
    for rel in REQUIRED:
        if not (export / rel).exists():
            (out / "preflight.fail").write_text(f"MISSING {rel}\n")
            return 2

    # Patches come from the EXPORT -- the pinned immutable tree.
    plan: list[tuple[str, list[str]]] = []
    if seq in ("A", "C"):
        subprocess.run(["git", "apply", R06], cwd=str(export), check=True)
        plan.append(("r06", R06_MODULES))
    if seq in ("B", "C"):
        subprocess.run(["git", "apply", MR], cwd=str(export), check=True)
        plan.append(("mr", MR_MODULES))

    failed = False
    for name, mods in plan:
        rc = run_invocation(
            name, ["nix", "develop", "--offline", "-c",
                   "python3", "-m", "unittest", *mods],
            export, out, deadline_at)
        if rc != 0:
            failed = True
            break

    # Sequence B's failing control, only after a green B run.
    if seq in ("B", "C") and not failed:
        src = export / "backend/tests/test_sandbox.py"
        text = src.read_text()
        old = "lines.append(_allow_write_work(scratch))"
        assert text.count(old) == 1, "control anchor missing"
        src.write_text(text.replace(old, "lines.append(_allow_write_work(work))"))
        rc = run_invocation(
            "mr-control", ["nix", "develop", "--offline", "-c",
                           "python3", "-m", "unittest", *MR_MODULES],
            export, out, deadline_at)
        # The control MUST fail; rc == 0 means the regression proves nothing.
        (out / "mr-control.verdict").write_text(
            "control-reddened\n" if rc != 0 else "CONTROL-STAYED-GREEN\n")

    # Cleanup: prove the group is gone, keep a failed export.
    leftovers = []
    for f in out.glob("*.pgid"):
        pg = int(f.read_text().strip())
        leftovers += group_members(pg)
    (out / "cleanup.status").write_text(
        f"leftover-processes={leftovers}\nexport={'kept' if failed else 'removed'}\n")
    if not failed and not leftovers:
        shutil.rmtree(export, ignore_errors=True)
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
