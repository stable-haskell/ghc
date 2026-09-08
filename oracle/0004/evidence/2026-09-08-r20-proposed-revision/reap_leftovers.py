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
import subprocess

from run_bounded import (            # the same contract the driver uses
    CENSUS_BUDGET_S, Deadline, DeadlineExceeded, HardDeadline, census,
    reap_group, EMPTY, MEMBERS, UNKNOWN,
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
        # A legacy bare-string entry carries no verifiable identity. Fail
        # closed: record it so the verdict cannot be CLEAN, and never signal.
        # Every field is type-checked here. A truthy non-string anchor made
        # a later .split() raise, and a missing name made a later lookup
        # raise -- so malformed evidence exited 1 instead of UNRESOLVED.
        if not isinstance(name, dict):
            problems.append(f"pgid {pgid} entry is "
                            f"{type(name).__name__}, not an object")
            continue
        if not isinstance(name.get("name"), str):
            problems.append(f"pgid {pgid} entry has no string 'name'")
            continue
        if not isinstance(name.get("anchor"), str) or not name["anchor"]:
            problems.append(f"pgid {pgid} has no ownership anchor; refusing "
                            f"to signal a group whose identity is unknown")
            continue
        groups[pgid] = name
    return groups, problems


def owns_group(pgid: int, anchor: str) -> bool:
    """Can this group be shown to be OURS? Currently: never.

    The previous implementation reduced the recorded command to its
    executable name and accepted any group containing it. That authenticates
    nothing: an old `nix develop ...` entry matches ANY replacement group
    running nix, and `sh ...` matches any unrelated shell. It also rejects
    legitimate surviving grandchildren once a differently-named leader has
    exited. It is executable-name matching, not creation identity, and the
    reused-PGID counterexample survives it unchanged.

    Rather than signal on an unsound predicate, this returns False until the
    group-anchor design in OWNERSHIP-AND-DEADLINE-DESIGN.md is implemented
    and reviewed. The consequence is deliberate and is not a silent
    weakening: the reaper reports UNRESOLVED and names the pgids for a human
    instead of killing something it cannot identify.
    """
    return False


def incompleteness(attempt_dir: Path) -> list[str]:
    """Why the ledger may be incomplete. Empty list means it is trustworthy.

    The presence of `cleanup.status` establishes nothing on its own -- it may
    itself record a failed publication, a leftover group, or a void run.
    """
    status = attempt_dir / "cleanup.status"
    if not status.is_file():
        return ["controller left no cleanup.status; the ledger may be "
                "missing any group registered after its last successful "
                "write, so completeness cannot be established"]
    try:
        rec = json.loads(status.read_text())
    except (OSError, ValueError) as e:
        return [f"cleanup.status unreadable ({e}); completeness unknown"]
    if not isinstance(rec, dict):
        return [f"cleanup.status root is {type(rec).__name__}, not an object"]

    # Require the full expected schema with explicit lists. `rec.get(k) or []`
    # read a missing key, {}, 0, false and "" as "no problems recorded" --
    # absence of evidence presented as evidence of absence.
    why: list[str] = []
    for field in ("voided", "leftover_groups", "failed"):
        if field not in rec:
            why.append(f"cleanup.status has no {field!r} field; it is not the "
                       f"record this tool knows how to trust")
        elif not isinstance(rec[field], list):
            why.append(f"cleanup.status {field!r} is "
                       f"{type(rec[field]).__name__}, not a list")
    if why:
        return why

    voided = rec["voided"]
    unpublished = [v for v in voided
                   if str(v).startswith("ownership-ledger-unpublished")]
    if unpublished:
        why.append(f"controller could not publish ownership: {unpublished}; "
                   f"groups may be missing from the ledger")
    elif voided:
        why.append(f"controller recorded the run void: {voided}")
    if rec["leftover_groups"]:
        why.append(f"controller recorded leftovers of its own: "
                   f"{rec['leftover_groups']}")
    return why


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
            for pgid, entry in sorted(groups.items()):
                name = entry["name"]
                state, _ = census(pgid)
                if state == EMPTY:
                    results[f"{name}:{pgid}"] = "already-gone"
                    continue
                if not owns_group(pgid, entry["anchor"]):
                    results[f"{name}:{pgid}"] = "ownership-unverified"
                    problems.append(
                        f"pgid {pgid} is live but its ownership cannot be "
                        f"established; not signalling. Inspect it by hand: "
                        f"ps -o pid=,command= -g {pgid}")
                    continue
                if state == UNKNOWN:
                    # Do not signal a group we cannot see, and do not call it
                    # clean either.
                    results[f"{name}:{pgid}"] = "census-unknown"
                    problems.append(f"census unknown for pgid {pgid}")
                    continue
                results[f"{name}:{pgid}"] = reap_group(pgid, None)
            # Inside the guard: this reads a file too, and putting it outside
            # reintroduced exactly the unbounded read just fixed for
            # load_groups.
            problems.extend(incompleteness(args.attempt_dir))
    except DeadlineExceeded as e:
        problems.append(f"cap reached: {e}")

    # Completeness is a separate question from what was reaped above, and it
    # applies to a NONEMPTY ledger too: group A recorded, group B's
    # publication fails, the controller dies -- this tool then reaps A and
    # would call it CLEAN while B is stranded. Checking only for an empty
    # ledger misses that entirely.
    #
    # Every positively owned group is still reaped, whatever this says. What
    # it decides is whether the result may be called CLEAN.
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
