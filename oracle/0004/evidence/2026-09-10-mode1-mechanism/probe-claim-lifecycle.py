# SPDX-License-Identifier: Apache-2.0
import sys, traceback, unittest
sys.path.insert(0, "scripts"); sys.path.insert(0, "tests/provenance")
import d9c_subprocess_budget as bm
R = type(bm._REAPER)
events = []
for name in ("try_claim_sole_wait", "release_sole_wait_claim", "mark_sole_wait_completed"):
    orig = getattr(R, name)
    def mk(n, o):
        def w(self, slot, *a, **k):
            rv = o(self, slot, *a, **k)
            st = [f for f in traceback.extract_stack()[:-1]
                  if "d9c_subprocess_budget" in f.filename or "owned_process_group_lease" in f.filename
                  or "stable_supervisor" in f.filename]
            events.append((n, rv, [f"{f.filename.split('/')[-1]}:{f.lineno} {f.name}" for f in st[-4:]]))
            return rv
        return w
    setattr(R, name, mk(name, orig))

import test_d9c_p0_slice2_stable_supervisor as T
suite = unittest.TestLoader().loadTestsFromName(
    "NinthAdversarialRemediationTests.test_identity_verification_failure_enriches_exact_proc", T)
unittest.TextTestRunner(verbosity=0).run(suite)
print("\n=== sole-wait claim lifecycle ===")
for n, rv, st in events:
    print(f"\n{n} -> {rv}")
    for f in st: print("     ", f)
