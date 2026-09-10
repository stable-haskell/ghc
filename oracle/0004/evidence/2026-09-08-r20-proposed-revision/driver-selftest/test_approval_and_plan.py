# SPDX-License-Identifier: Apache-2.0
"""Coverage for the two changes that had none: the approval gate and the
admission arithmetic.

A full review round passed over a dead `return 3` inside the approval block
precisely because nothing exercised it. These are the highest-consequence
changes in the driver and were the only two with no test.

    timeout 60 python3 test_approval_and_plan.py
"""
import pathlib, sys
sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
import run_bounded as d

FAIL = 0
def check(name, ok, detail=""):
    global FAIL
    FAIL += not ok
    print(f"  {'PASS' if ok else 'FAIL'}  {name}" + (f"  [{detail}]" if detail else ""))

OID = "abcdef0123456789abcdef0123456789abcdef01"

def admits(text, seq, oid):
    a = d.parse_approval(text)
    return a.get("sequence") == seq and a.get("commit") == oid

# --- the attacks the substring version failed ---
check("exact sequence and commit admits", admits(f"sequence=A\ncommit={OID}\n", "A", OID))
check("a PREFIX of the approved commit is refused",
      not admits(f"sequence=A\ncommit={OID}\n", "A", "abc"))
check("the approved commit does not admit a longer one",
      not admits(f"sequence=A\ncommit=abc\n", "A", OID))
check("'sequence=A is NOT approved' does not approve A",
      not admits("sequence=A is NOT approved\ncommit=%s\n" % OID, "A", OID))
check("sequence=AB does not approve A", not admits(f"sequence=AB\ncommit={OID}\n", "A", OID))
check("a missing commit line is refused", not admits("sequence=A\n", "A", OID))
check("a key inside a comment approves nothing",
      not admits(f"# sequence=A\n# commit={OID}\n", "A", OID))
check("CRLF is handled", admits(f"sequence=A\r\ncommit={OID}\r\n", "A", OID))
check("surrounding whitespace is stripped", admits(f"  sequence = A \n commit = {OID} \n", "A", OID))
check("a trailing comment on a value fails closed (not stripped)",
      not admits(f"sequence=A\ncommit={OID} # ok\n", "A", OID))
check("duplicate keys: last wins (declared weakness)",
      admits(f"sequence=B\nsequence=A\ncommit={OID}\n", "A", OID))

# --- the admission arithmetic ---
w = d.TOTAL_BUDGET_S - d.CLEANUP_BUDGET_S
needs = {s: d.plan_need(s) for s in "ABC"}
check("only sequence A is admissible under the proposed budget",
      needs["A"] <= w and needs["B"] > w and needs["C"] > w,
      f"A={needs['A']:.0f} B={needs['B']:.0f} C={needs['C']:.0f} vs {w:.0f}")
check("the reap term is charged (plan exceeds the bare step sum)",
      needs["A"] > 990, f"A={needs['A']:.0f} > 990 bare-step sum")
# Explicit arithmetic, not a tautology. An earlier version of this check ended
# in `or True` and could never fail -- the same "test asserts its own premise"
# defect this suite exists to catch, written into the suite meant to catch it.
per_step_reap = (d.CENSUS_BUDGET_S                       # entry census
                 + (d.TERM_GRACE_S + d.CENSUS_BUDGET_S)  # TERM grace + overrun
                 + (d.KILL_GRACE_S + d.CENSUS_BUDGET_S)  # KILL grace + overrun
                 + d.CENSUS_BUDGET_S)                    # final census
check("per-step reap bound is 120s, not 90s", per_step_reap == 120.0,
      f"{per_step_reap}s")
bare = {"A": 990.0, "B": 1590.0, "C": 2550.0}   # sums without the reap term
steps = {"A": 6, "B": 8, "C": 13}
for s in "ABC":
    want = bare[s] + steps[s] * per_step_reap
    check(f"plan_need({s}) == bare {bare[s]:.0f} + {steps[s]}x{per_step_reap:.0f}",
          d.plan_need(s) == want, f"got {d.plan_need(s):.0f}, want {want:.0f}")

print(f"\n{'ALL PASS' if not FAIL else str(FAIL) + ' FAILED'}")
sys.exit(1 if FAIL else 0)
