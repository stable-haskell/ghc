#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Bounded `java -jar` runner for generated-Haskell smoke/acceptance execution.

Supervision belongs to TEST EXECUTION ONLY. The documented user UX remains
plain `java -jar Hello.jar`; this wrapper exists so no owned run is left
unsupervised (a client wait is not a process cap).

Behavior:
  - Launches `[java, -jar, <jar>, ...args]` via argv list (no shell) in a new
    session (own process group), so a re-exec/supervised child inside the
    launcher cannot escape the timeout.
  - Bounded `communicate(timeout)`; on timeout kills ONLY the owned group
    (SIGKILL) and reaps.
  - After reap, read-only `killpg(pgid, 0)` must report ESRCH (group gone).
    If the query is denied or the group survives, the orphan verdict is
    UNKNOWN/SURVIVED and is reported, never printed as clean.
  - Preserves raw stdout bytes, stderr bytes, and exit status on files.

Exit codes: jar's own rc when the harness is clean; 124 on timeout;
125 when orphan verdict is unknown/survived (raw rc still printed).
Environment is inherited; clean-env acceptance is the E2E driver's job.
"""
import os
import signal
import subprocess
import sys


def main(argv):
    if len(argv) < 5 or argv[1] != "--timeout":
        print(
            "usage: bounded_jar_run.py --timeout SECS --out STDOUT --err STDERR "
            "--jar JAR [ARGS...]",
            file=sys.stderr,
        )
        return 2
    try:
        timeout = float(argv[2])
    except ValueError:
        print("bounded_jar_run: bad timeout", file=sys.stderr)
        return 2
    rest = argv[3:]
    # Single-pass flag scan: first occurrence of each flag wins, exactly
    # like the previous repeated ``list.index`` lookups.
    first: dict[str, int] = {}
    for pos, token in enumerate(rest):
        if token in ("--out", "--err", "--jar") and token not in first:
            first[token] = pos
    try:
        out = rest[first["--out"] + 1]
        err = rest[first["--err"] + 1]
        jar = rest[first["--jar"] + 1]
    except (KeyError, IndexError):
        print("bounded_jar_run: missing --out/--err/--jar", file=sys.stderr)
        return 2
    jar_args = rest[first["--jar"] + 2 :]
    java_home = os.environ.get("JAVA_HOME")
    java = os.path.join(java_home, "bin", "java") if java_home else "java"
    cmd = [java, "-jar", jar] + jar_args
    with open(out, "wb") as f_out, open(err, "wb") as f_err:
        proc = subprocess.Popen(
            cmd, stdout=f_out, stderr=f_err, start_new_session=True
        )
        pgid = os.getpgid(proc.pid)
        try:
            rc = proc.wait(timeout=timeout)
        except subprocess.TimeoutExpired:
            try:
                os.killpg(pgid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            rc = proc.wait()
            print(f"RC={rc} TIMEOUT after {timeout}s (owned group killed)")
            return 124
    try:
        os.killpg(pgid, 0)
        survived = True
    except ProcessLookupError:
        survived = False
    except PermissionError:
        print(f"RC={rc} ORPHAN-VERDICT=UNKNOWN (group query denied)")
        return 125
    if survived:
        print(f"RC={rc} ORPHAN-VERDICT=SURVIVED pgid={pgid}")
        return 125
    print(f"RC={rc} ORPHAN-VERDICT=CLEAN pgid={pgid} reaped")
    return rc


if __name__ == "__main__":
    sys.exit(main(sys.argv))
