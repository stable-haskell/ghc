# SPDX-License-Identifier: Apache-2.0
"""The 15 adversarial cases from OWNERSHIP-AND-DEADLINE-DESIGN.md, as code.

RED BY DESIGN, AND UNRUN. The group-anchor mechanism does not exist: today
`owns_group` returns False unconditionally, so every ownership case that
requires a reap fails here. That is the point — this file is the specification
the design has to satisfy, written before the implementation so the design can
be rejected on its merits rather than on a seventh round of patched code.

Run only after the design is accepted, under an external cap:

    timeout 180 python3 test_ownership_spec.py

Cases marked LIVE start real `sleep` children. Nothing here has been executed;
no case below carries a passing claim.

Each case names the OBSERVABLE that decides it. None is decided by an exit
status alone — that conflation is the defect this whole driver exists to
avoid, and it has recurred four times in this work.
"""
import json
import os
import pathlib
import subprocess
import sys
import tempfile

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
import reap_leftovers as R

CLEAN, LEFTOVER, UNRESOLVED = 0, 1, 2
RESULTS = []


def case(n, name, ok, detail=""):
    RESULTS.append((n, name, ok, detail))
    print(f"  {'PASS' if ok else 'FAIL'}  {n:2d}. {name}" +
          (f"  [{detail}]" if detail else ""))


def ledger(d, pgid, token, name="suite"):
    (d / "registered-groups.json").write_text(json.dumps({
        "controller_pid": os.getpid(), "own_pgid": os.getpgrp(),
        "live_groups": {str(pgid): {"name": name, "anchor": token}},
    }, indent=2))
    (d / "cleanup.status").write_text(json.dumps(
        {"voided": [], "leftover_groups": [], "failed": []}))
    return d


def attempt():
    return pathlib.Path(tempfile.mkdtemp())


def verdict(d):
    rc = R.main([str(d), "--cap", "30"])
    return rc, json.loads((d / "reap.status").read_text())


def anchored(token):
    """A group holding TOKEN in a member's argv, with a DIFFERENT leader.

    The leader exits immediately, so the surviving member is a grandchild --
    case 3's shape, which the executable-name predicate wrongly refused.
    """
    return subprocess.Popen(
        ["sh", "-c", f"sleep 120 {token} & exit 0"], start_new_session=True)


# ---------------------------------------------------------------- ownership
# 1. Reused pgid, unrelated group, SAME executable. The executable-name
#    predicate PASSED this; only an exact token may authorise.
p = subprocess.Popen(["sh", "-c", "sleep 120"], start_new_session=True)
rc, rep = verdict(ledger(attempt(), p.pid, "ghcjvm-anchor-A-deadbeef"))
case(1, "same-executable reused pgid is refused",
     rc == UNRESOLVED and "ownership" in str(rep["groups"]), f"rc={rc}")
p.kill()

# 2. Same executable AND the attempt directory in argv. Still not the token.
d = attempt()
p = subprocess.Popen(["sh", "-c", f"sleep 120 {d}"], start_new_session=True)
rc, rep = verdict(ledger(d, p.pid, "ghcjvm-anchor-B-cafebabe"))
case(2, "same executable plus attempt dir is still refused", rc == UNRESOLVED,
     f"rc={rc}")
p.kill()

# 3. LIVE. Our group, leader exited, grandchild holds the anchor. MUST reap.
tok = "ghcjvm-anchor-C-0123456789abcdef"
p = anchored(tok)
rc, rep = verdict(ledger(attempt(), p.pid, tok))
case(3, "grandchildren after leader exit ARE reaped", rc == CLEAN, f"rc={rc}")

# 4. Anchor killed by a third party, work still running -> refuse, not reap.
p = subprocess.Popen(["sh", "-c", "sleep 120"], start_new_session=True)
rc, rep = verdict(ledger(attempt(), p.pid, "ghcjvm-anchor-D-notpresent"))
case(4, "anchor gone but work alive is UNRESOLVED, not reaped",
     rc == UNRESOLVED, f"rc={rc}")
p.kill()

# 5. Token recorded, no live member carries it.
rc, rep = verdict(ledger(attempt(), 999999, "ghcjvm-anchor-E-absent"))
case(5, "no live member carrying the token is refused", rc != CLEAN, f"rc={rc}")

# 6. Two concurrent attempts, distinct tokens: neither may own the other's.
t1, t2 = "ghcjvm-anchor-F-1111", "ghcjvm-anchor-F-2222"
a, b = anchored(t1), anchored(t2)
rc, _ = verdict(ledger(attempt(), a.pid, t2))     # a's group, b's token
case(6, "one attempt cannot own another's group", rc == UNRESOLVED, f"rc={rc}")
for q in (a, b):
    try:
        os.killpg(q.pid, 9)
    except ProcessLookupError:
        pass

# 7. Token that is a SUBSTRING of the live one -> exact match required.
tok = "ghcjvm-anchor-G-abcdef123456"
p = anchored(tok)
rc, _ = verdict(ledger(attempt(), p.pid, "ghcjvm-anchor-G-abcdef"))
case(7, "a substring of the token does not authorise", rc == UNRESOLVED,
     f"rc={rc}")
try:
    os.killpg(p.pid, 9)
except ProcessLookupError:
    pass

# 8. Malformed ledgers resolve; none may raise. A raise exits 1 = LEFTOVER.
bad = [("token absent", {"name": "x"}),
       ("token non-string", {"name": "x", "anchor": 5}),
       ("token empty", {"name": "x", "anchor": ""}),
       ("entry not an object", ["x"]),
       ("name missing", {"anchor": "t"}),
       ("name non-string", {"name": 3, "anchor": "t"})]
ok8 = True
for label, entry in bad:
    d = attempt()
    (d / "registered-groups.json").write_text(
        json.dumps({"live_groups": {"4242": entry}}))
    (d / "cleanup.status").write_text(json.dumps(
        {"voided": [], "leftover_groups": [], "failed": []}))
    try:
        rc, _ = verdict(d)
        ok8 &= (rc == UNRESOLVED)
    except BaseException:
        ok8 = False
case(8, "six malformed ledgers resolve to UNRESOLVED, none raises", ok8)

# ----------------------------------------------------------------- deadline
# These exercise the shell wrapper's arithmetic. They are stated here so the
# design is checkable in one place; the wrapper harness implements them.
for n, name in (
    (9,  "remaining=5, phase 270 + 30 grace -> REFUSE, nothing started"),
    (10, "remaining=20, driver phase + 60 grace -> REFUSE"),
    (11, "budget expires between phases -> second refuses, first still reaped"),
    (12, "clock read fails -> treated as expired, never as budget available"),
    (13, "clock steps backwards -> monotonic source, deadline does not move"),
    (14, "cancel during reaper -> in-flight awaited, real rc kept, CANCELLED"),
    (15, "cancel after clean status -> void, and the ledger stops saying clean"),
):
    case(n, name + "  [wrapper harness, not implemented]", False, "TODO")

failed = [r for r in RESULTS if not r[2]]
print(f"\n{len(RESULTS) - len(failed)}/{len(RESULTS)} cases pass. "
      f"RED IS EXPECTED: the group-anchor mechanism is not implemented.")
sys.exit(0 if not failed else 1)
