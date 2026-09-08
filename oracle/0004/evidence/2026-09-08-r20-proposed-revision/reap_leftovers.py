#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Clean up child groups the controller could not, under a hard cap.

An external timeout kills the controller; it does NOT own the child sessions,
which are separate process groups by construction. The controller publishes
their pgids to registered-groups.json as it registers them, so this finishes
the job.

    python3 reap_leftovers.py <attempt-dir> [--cap SECONDS]

It IMPORTS the driver's census and reaping rather than reimplementing them.
The first version of this tool was a shell script that reimplemented both and
reintroduced the fail-open census the driver had just fixed: a failed `ps`
meant "no group" and so skipped the KILL, and the final `ps | grep` reported
success on the grep's status after a census error.

Three outcomes, never two:
    0  CLEAN       every recorded group verified gone
    1  LEFTOVER    a group is definitely still alive
    2  UNRESOLVED  the census failed, or the registry is missing or corrupt

UNRESOLVED is not clean. A missing registry file is not proof that nothing
was registered -- the controller may have died before its first write.
"""
from __future__ import annotations

import argparse
import json
import os
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from run_bounded import (            # the same contract the driver uses
    Deadline, DeadlineExceeded, HardDeadline, census, reap_group,
    EMPTY, MEMBERS, UNKNOWN,
)

DEFAULT_CAP_S = 180.0


def load_groups(path: Path) -> tuple[dict[int, str], list[str]]:
    """Read the registry. Anything unreadable or malformed is a problem."""
    problems: list[str] = []
    if not path.is_file():
        return {}, [f"registry missing: {path}"]
    try:
        raw = json.loads(path.read_text())
    except (OSError, ValueError) as e:
        return {}, [f"registry unreadable: {e}"]
    # A list, string or number at the root would raise on .get and exit 1,
    # which the wrapper reads as LEFTOVER -- a wrong verdict, not a crash.
    # Every malformed root shape is UNRESOLVED.
    if not isinstance(raw, dict):
        return {}, [f"registry root is {type(raw).__name__}, not an object"]
    live = raw.get("live_groups")
    if not isinstance(live, dict):
        return {}, ["registry has no live_groups object"]

    own = os.getpgrp()
    groups: dict[int, str] = {}
    for key, name in live.items():
        try:
            pgid = int(key)
        except (TypeError, ValueError):
            problems.append(f"non-integer pgid {key!r}")
            continue
        if pgid <= 0:
            # A non-positive pgid would make kill(-pgid) mean "every process
            # I may signal" or "this group". Never signal it.
            problems.append(f"non-positive pgid {pgid}")
            continue
        if pgid == own:
            problems.append(f"pgid {pgid} is this reaper's own group")
            continue
        groups[pgid] = str(name)
    return groups, problems


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("attempt_dir", type=Path)
    ap.add_argument("--cap", type=float, default=DEFAULT_CAP_S)
    args = ap.parse_args(argv)

    registry = args.attempt_dir / "registered-groups.json"
    results: dict[str, str] = {}
    groups: dict[int, str] = {}
    problems: list[str] = []
    deadline = Deadline(args.cap)

    try:
        # Inside the guard: reading the registry is I/O on a path that may
        # itself be wedged, and it was previously outside every bound.
        with HardDeadline(deadline):
            groups, problems = load_groups(registry)
            for pgid, name in sorted(groups.items()):
                state, _ = census(pgid)
                if state == EMPTY:
                    results[f"{name}:{pgid}"] = "already-gone"
                    continue
                if state == UNKNOWN:
                    # Do not signal a group we cannot see, and do not call it
                    # clean either.
                    results[f"{name}:{pgid}"] = "census-unknown"
                    problems.append(f"census unknown for pgid {pgid}")
                    continue
                results[f"{name}:{pgid}"] = reap_group(pgid, None)
    except DeadlineExceeded as e:
        problems.append(f"cap reached: {e}")

    leftover = [k for k, v in results.items() if v == MEMBERS]
    unresolved = problems or [k for k, v in results.items()
                              if v not in ("already-gone", EMPTY)]
    verdict = ("LEFTOVER" if leftover else
               "UNRESOLVED" if unresolved else "CLEAN")
    report = {"verdict": verdict, "registry": str(registry),
              "groups": results, "problems": problems}
    print(json.dumps(report, indent=2))
    try:
        (args.attempt_dir / "reap.status").write_text(
            json.dumps(report, indent=2) + "\n")
    except OSError:
        pass
    return {"CLEAN": 0, "LEFTOVER": 1, "UNRESOLVED": 2}[verdict]


if __name__ == "__main__":
    sys.exit(main())
