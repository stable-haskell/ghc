# SPDX-License-Identifier: Apache-2.0
"""Tests for reap_leftovers.py. WRITTEN BUT NOT YET RUN (resource hold).

Run under an external cap, like the other live helper:
    timeout 120 python3 test_reaper.py

Most cases spawn nothing. The two marked LIVE start one `sleep 60` each.

The point of these is the distinction the shell version got wrong: a census
that fails, a registry that is missing, and a registry that is corrupt are
all UNRESOLVED. None of them is CLEAN. "I could not see any processes" and
"there are no processes" are different findings.
"""
import json
import os
import pathlib
import subprocess
import sys
import tempfile
import time

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
import reap_leftovers as R

FAIL = 0
CLEAN, LEFTOVER, UNRESOLVED = 0, 1, 2


def check(name, ok, detail=""):
    global FAIL
    FAIL += not ok
    print(f"  {'PASS' if ok else 'FAIL'}  {name}" + (f"  [{detail}]" if detail else ""))


# A controller that finished cleanly publishes all three fields explicitly.
COMPLETE_STATUS = {"voided": [], "leftover_groups": [], "failed": []}


def entry(name, anchor="sh"):
    """A ledger entry carrying a verifiable ownership anchor.

    A bare string is the legacy shape and is now refused: a pgid is a number,
    numbers are reused, and a group with no anchor cannot be shown to be ours.
    """
    return {"name": name, "anchor": anchor}


def attempt(payload=None, raw=None, status=COMPLETE_STATUS):
    """An attempt directory with a registry, and by default a complete status.

    CLEAN requires BOTH a readable ledger and a completion record: an empty
    ledger with no cleanup.status is a controller that died before publishing,
    not a controller that had nothing to publish. Positive fixtures therefore
    have to supply a complete status; passing status=None is the negative.
    """
    d = pathlib.Path(tempfile.mkdtemp())
    if raw is not None:
        (d / "registered-groups.json").write_text(raw)
    elif payload is not None:
        (d / "registered-groups.json").write_text(json.dumps(payload, indent=2))
    if status is not None:
        (d / "cleanup.status").write_text(json.dumps(status, indent=2))
    return d


def verdict(d, cap=30.0):
    rc = R.main([str(d), "--cap", str(cap)])
    report = json.loads((d / "reap.status").read_text())
    return rc, report


# --- registry shapes: never CLEAN on absent or unreadable evidence ---
rc, rep = verdict(attempt(payload=None))
check("missing registry is UNRESOLVED, not 'nothing registered'",
      rc == UNRESOLVED and rep["verdict"] == "UNRESOLVED", f"rc={rc}")

rc, rep = verdict(attempt(raw="{not json"))
check("corrupt registry is UNRESOLVED", rc == UNRESOLVED, f"rc={rc}")

rc, rep = verdict(attempt(payload={"controller_pid": 1}))
check("registry without live_groups is UNRESOLVED", rc == UNRESOLVED, f"rc={rc}")

rc, rep = verdict(attempt(payload={"live_groups": {}}))
check("empty ledger WITH a complete status is CLEAN",
      rc == CLEAN and rep["verdict"] == "CLEAN", f"rc={rc}")

rc, rep = verdict(attempt(payload={"live_groups": {}}, status=None))
check("empty ledger with NO cleanup.status is UNRESOLVED",
      rc == UNRESOLVED, f"rc={rc}")

rc, rep = verdict(attempt(payload={"live_groups": {}}, status={"voided": []}))
check("status missing required fields is UNRESOLVED", rc == UNRESOLVED, f"rc={rc}")

rc, rep = verdict(attempt(payload={"live_groups": {}},
                          status={"voided": ["ownership-ledger-unpublished:x"],
                                  "leftover_groups": [], "failed": []}))
check("status recording a publication failure is UNRESOLVED",
      rc == UNRESOLVED, f"rc={rc}")

# --- pgid validation: never signal something dangerous ---
own = os.getpgrp()
rc, rep = verdict(attempt(payload={"live_groups": {str(own): entry("self")}}))
check("the reaper's own group is refused, not signalled",
      rc == UNRESOLVED and any("own group" in p for p in rep["problems"]),
      f"rc={rc}")

for bad, label in ((0, "zero"), (-1, "negative")):
    rc, rep = verdict(attempt(payload={"live_groups": {str(bad): entry("x")}}))
    check(f"a {label} pgid is refused (kill(-pgid) would be catastrophic)",
          rc == UNRESOLVED, f"rc={rc}")

rc, rep = verdict(attempt(payload={"live_groups": {"not-a-pid": entry("x")}}))
check("a non-integer pgid is refused", rc == UNRESOLVED, f"rc={rc}")

rc, rep = verdict(attempt(payload={"live_groups": {"4242": "legacy-bare-name"}}))
check("a legacy entry with no anchor is refused, not signalled",
      rc == UNRESOLVED and any("anchor" in q for q in rep["problems"]), f"rc={rc}")

# --- a group that has already finished ---
p = subprocess.Popen(["sh", "-c", "exit 0"], start_new_session=True)
p.wait()
rc, rep = verdict(attempt(payload={"live_groups": {str(p.pid): entry("finished")}}))
check("an already-finished group, with a complete status, is CLEAN",
      rc == CLEAN, f"rc={rc} {rep['groups']}")

# --- LIVE: a real group is actually reaped ---
live = subprocess.Popen(["sh", "-c", "sleep 60 & sleep 60"],
                        start_new_session=True)
time.sleep(0.5)
rc, rep = verdict(attempt(payload={"live_groups": {str(live.pid): entry("suite-mr")}}))
check("LIVE: a real leftover group is reaped and reported CLEAN",
      rc == CLEAN, f"rc={rc} {rep['groups']}")
try:
    os.kill(live.pid, 0)
    still = True
except (ProcessLookupError, PermissionError):
    still = False
check("LIVE: the reaped leader is really gone", not still)
live.wait(timeout=10)

print(f"\n{'ALL PASS' if not FAIL else str(FAIL) + ' FAILED'}")
sys.exit(1 if FAIL else 0)
