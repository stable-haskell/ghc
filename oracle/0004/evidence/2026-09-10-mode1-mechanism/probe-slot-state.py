# SPDX-License-Identifier: Apache-2.0
"""Read-only diagnosis: why does retain_incomplete return False for the exact proc?

Runs the failing test with retain_incomplete wrapped to report which gate fired.
Changes no source file.
"""
import sys, unittest
sys.path.insert(0, "scripts")
sys.path.insert(0, "tests/provenance")
import d9c_subprocess_budget as bm

R = bm._REAPER
orig = type(R).retain_incomplete
REPORT = []

def probe(self, proc, **kw):
    slot = kw["slot"]
    with self._lock:
        state = {
            "registered_here":   self._slot_registered_here(slot),
            "launch_in_progress": slot.launch_in_progress,
            "slot.proc is None": slot.proc is None,
            "slot.proc is proc": slot.proc is proc,
            "lease_cleanup_active": slot.lease_cleanup_active,
            "signal_claimed": slot.signal_claimed,
            "sole_wait_claimed": slot.sole_wait_claimed,
            "wait_invoked": slot.wait_invoked,
            "anchor_close_claimed": slot.anchor_close_claimed,
            "anchor_closed": slot.anchor_closed,
            "has_active_claims": self._slot_has_active_claims(slot),
        }
    rv = orig(self, proc, **kw)
    state["RETURNED"] = rv
    REPORT.append(state)
    return rv

type(R).retain_incomplete = probe

import test_d9c_p0_slice2_stable_supervisor as T
suite = unittest.TestLoader().loadTestsFromName(
    "NinthAdversarialRemediationTests.test_identity_verification_failure_enriches_exact_proc", T)
res = unittest.TextTestRunner(verbosity=0).run(suite)

print("\n=== retain_incomplete calls, in order ===")
for i, s in enumerate(REPORT):
    print(f"--- call {i+1} (proc = {'unrelated' if i==0 else 'EXACT'}) -> {s['RETURNED']}")
    for k, v in s.items():
        if k != "RETURNED":
            print(f"      {k:24} {v}")
print("\ntest failures:", len(res.failures), "errors:", len(res.errors))
