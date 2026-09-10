# SPDX-License-Identifier: Apache-2.0
"""HIGH 5: the ledger must never publish a state that was never true.

Run under an external cap:  timeout 60 python3 test_registry_concurrency.py

The invariant: at any moment when the lock is held, the published file equals
the in-memory truth. Both reads MUST be taken under the same lock the publish
holds -- an earlier version of this test read the file and the truth at
different instants and reported a false positive, which is the same
"test encodes an assumption" defect this suite exists to avoid.
"""
import json, pathlib, sys, tempfile, threading
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
import run_bounded as d

reg = d.Registry.__new__(d.Registry); d.Registry.__init__(reg)
out = pathlib.Path(tempfile.mkdtemp()); reg.bind(out / "reg.json")
stop = threading.Event(); bad = []; checks = [0]

def churn(base):
    for i in range(500):
        reg.add(base + i, f"g{i}", anchor="sh")
        reg.drop(base + i)

def watch():
    while not stop.is_set():
        with reg.lock:
            truth = {str(k) for k in reg.groups}
            try:
                live = set(json.loads((out / "reg.json").read_text())["live_groups"])
            except Exception as e:
                bad.append(f"unreadable/torn: {type(e).__name__}: {e}"); continue
        checks[0] += 1
        if live != truth:
            bad.append(f"published {sorted(live)} != truth {sorted(truth)}")

ts = [threading.Thread(target=churn, args=(10000,)),
      threading.Thread(target=churn, args=(20000,))]
w = threading.Thread(target=watch, daemon=True); w.start()
for x in ts: x.start()
for x in ts: x.join()
stop.set(); w.join(timeout=2)

fail = 0
def check(name, ok, detail=""):
    global fail
    fail += not ok
    print(f"  {'PASS' if ok else 'FAIL'}  {name}" + (f"  [{detail}]" if detail else ""))

check("published ledger always equals truth under the lock", not bad,
      f"{checks[0]} locked comparisons, {len(bad)} mismatches")
check("no publish failures", not reg.publish_failures, str(reg.publish_failures[:2]))
check("no leftover .tmp files (unique names, cleaned on error)",
      not list(out.glob("*.tmp")))
try:
    reg.add(reg.own, "self")
    check("registering our own pgid is refused", False, "no exception")
except RuntimeError:
    check("registering our own pgid raises (survives -O, unlike assert)", True)
print(f"\n{'ALL PASS' if not fail else str(fail) + ' FAILED'}")
sys.exit(1 if fail else 0)
