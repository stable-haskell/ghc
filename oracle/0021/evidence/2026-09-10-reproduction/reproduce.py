# SPDX-License-Identifier: Apache-2.0
"""Reproduce the stranded findings at HEAD. Read-only where possible; every
process-spawning probe is bounded and cleans up unconditionally.

Goal 0021's reconciliation gate step 2 requires each finding to be verified as
still reproducing, and any that does not to be RECORDED, not dropped. This is
that verification. It repairs nothing.

Synthetic values only. No real credential is read or printed.
"""
from __future__ import annotations
import ast, os, signal, subprocess, sys, time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
assert (ROOT / "AGENTS.md").exists(), f"ROOT wrong: {ROOT}"
sys.path.insert(0, str(ROOT / "scripts"))
results: list[tuple[str, str, str]] = []


def record(fid: str, verdict: str, detail: str) -> None:
    results.append((fid, verdict, detail))
    print(f"{fid:5} {verdict:14} {detail}", flush=True)


def r02_sanitizer() -> None:
    """R02: name denylist + unrestricted NIX_/LC_ prefix retention."""
    from agent_env import sanitize_env
    survive = {}
    for k, v in [("NIX_CONFIG", "access-tokens = example.invalid=SYNTHETIC"),
                 ("NIX_TOKEN", "SYNTHETIC"), ("LC_TOKEN", "SYNTHETIC")]:
        survive[k] = k in sanitize_env({k: v})
    stripped = "NIX_SECRET" not in sanitize_env({"NIX_SECRET": "SYNTHETIC"})
    ok = all(survive.values()) and stripped
    record("R02", "REPRODUCES" if ok else "DOES NOT REPRO",
           f"survive={survive} NIX_SECRET stripped={stripped}")


def r03_status_overwrite() -> None:
    """R03: the child report's own status is never consulted before it is set.

    Two earlier predicates here were wrong, in opposite directions, and both
    were proxies rather than the property. "Is the node inside any If/Try in the
    file" is true of nearly every statement -> false DOES-NOT-REPRODUCE. "Is any
    If/Try between the node and its function" then called a broad wrapping `try:`
    a guard -> false again. The property R03 actually names is: **does anything
    branch on the report's OWN status before that status is overwritten?**
    """
    src = (ROOT / "scripts/run_agent.py").read_text(encoding="utf-8")
    tree = ast.parse(src)

    def reads_report_status(test) -> bool:
        for sub in ast.walk(test):
            if (isinstance(sub, ast.Subscript) and isinstance(sub.value, ast.Name)
                    and sub.value.id == "report"
                    and isinstance(sub.slice, ast.Constant) and sub.slice.value == "status"):
                return True
            if (isinstance(sub, ast.Call) and isinstance(sub.func, ast.Attribute)
                    and sub.func.attr == "get" and isinstance(sub.func.value, ast.Name)
                    and sub.func.value.id == "report" and sub.args
                    and getattr(sub.args[0], "value", None) == "status"):
                return True
        return False

    # Corrections three and four to this one predicate, both recorded because
    # the fourth would have PASSED the defective file.
    #   3. Asking only for a BRANCH on the report's status was right for
    #      detecting the original defect and wrong as a test of the repair: the
    #      repair consumes the status by passing it to a resolver, not by
    #      branching, so the probe called a repaired file unrepaired.
    #   4. Widening to "any node that mentions report['status']" then counted
    #      the WRITE `report["status"] = status` as a read, because walking an
    #      Assign walks its target too. That made the probe vacuous: it reported
    #      the ORIGINAL, defective code as repaired.
    # The property is consumption in a VALUE position -- read the value side of
    # an assignment, the test of a branch, the arguments of a call, never a
    # store target.
    def value_positions(node):
        if isinstance(node, ast.Assign):
            return [node.value]
        if isinstance(node, (ast.If, ast.While)):
            return [node.test]
        if isinstance(node, ast.Assert):
            return [node.test]
        if isinstance(node, ast.Call):
            return list(node.args) + [kw.value for kw in node.keywords]
        return []

    consumers = sorted({
        n.lineno for n in ast.walk(tree)
        if any(reads_report_status(pos) for pos in value_positions(n))
    })
    branches = consumers
    writes = [n.lineno for n in ast.walk(tree)
              if isinstance(n, ast.Assign) and len(n.targets) == 1
              and isinstance(n.targets[0], ast.Subscript)
              and isinstance(n.targets[0].value, ast.Name)
              and n.targets[0].value.id == "report"
              and isinstance(n.targets[0].slice, ast.Constant)
              and n.targets[0].slice.value == "status"]
    ok = bool(writes) and not branches
    record("R03", "REPRODUCES" if ok else "DOES NOT REPRO",
           f"report['status'] written at {writes}; conditions branching on the "
           f"report's own status: {branches or 'NONE'} -- if NONE, a zero-exit "
           f"child reporting failed is saved as the derived status")


def r08_network_policy() -> None:
    """R08: network_policy never consumed; network_compliant hardcoded True."""
    src = (ROOT / "scripts/run_agent.py").read_text(encoding="utf-8")
    consumed = src.count("network_policy")
    hardcoded = '"network_compliant": True' in src
    ok = consumed == 0 and hardcoded
    record("R08", "REPRODUCES" if ok else "DOES NOT REPRO",
           f"network_policy occurrences={consumed} network_compliant=True hardcoded={hardcoded}")


def r01_group_liveness() -> None:
    """R01: process_group_alive tests only the leader.

    Bounded: the sleeper gets a 5s lifetime of its own AND is killed in
    `finally`, so the probe cannot leave a stray process even if it fails.
    """
    from agent_supervisor import process_group_alive
    leader = subprocess.Popen(
        [sys.executable, "-c",
         "import subprocess,sys,os;"
         "subprocess.Popen([sys.executable,'-c','import time;time.sleep(5)']);"
         "sys.exit(0)"],
        start_new_session=True)
    pgid = os.getpgid(leader.pid)
    leader.wait(timeout=10)
    time.sleep(0.4)
    try:
        # L6, review round 2. This asked process_group_alive -- the predicate
        # under repair -- so a census that always answered [] would have made
        # the finding look fixed. Ask the KERNEL: a live, non-zombie row in the
        # leader's pgid is the ground truth.
        rows = subprocess.check_output(["ps", "-eo", "pid=,pgid=,state="], text=True)
        live_members = []
        for row in rows.splitlines():
            parts = row.split(maxsplit=2)
            if len(parts) < 2:
                continue
            try:
                mpid, mpgid = int(parts[0]), int(parts[1])
            except ValueError:
                continue
            state = parts[2].strip() if len(parts) > 2 else ""
            if mpgid == pgid and not state.upper().startswith("Z"):
                live_members.append(mpid)
        really_alive = bool(live_members)
        reported = process_group_alive(leader.pid)
        ok = really_alive and not reported
        record("R01", "REPRODUCES" if ok else "DOES NOT REPRO",
               f"leader exited 0; live non-zombie members (from ps)={really_alive}; "
               f"process_group_alive(leader)={reported}")
    finally:
        try:
            os.killpg(pgid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError):
            pass


def r04_wall_cap() -> None:
    """R04: the wrapper's loop blocks in readline() before checking the cap.

    Static: the readline() call precedes the deadline comparison, and the
    EOF/exit branch can break before the cap is examined at all.
    """
    # Defect 5 in this probe: it scanned raw source text, so it matched
    # `readline()` inside the REPAIR's own explanatory comment and reported a
    # line number from prose. Comments are stripped first now -- a probe that
    # reads commentary is measuring the wrong document.
    raw = (ROOT / "scripts/build_native_ghc.sh").read_text(encoding="utf-8").split("\n")
    src = [("" if l.lstrip().startswith("#") else l) for l in raw]
    blocking_read = next((i for i, l in enumerate(src) if ".readline()" in l), None)
    cap = next((i for i, l in enumerate(src) if "time.monotonic() - start > timeout" in l), None)
    brk = next((i for i, l in enumerate(src) if "proc.poll() is not None" in l), None)
    selector = any("selectors" in l for l in src)
    # R04's property: is the deadline examined before the loop can block?
    reproduces = blocking_read is not None and cap is not None and blocking_read < cap
    record("R04", "REPRODUCES" if reproduces else "DOES NOT REPRO",
           f"blocking readline={blocking_read + 1 if blocking_read is not None else None} "
           f"cap-check={cap + 1 if cap is not None else None} "
           f"exit-break={brk + 1 if brk is not None else None} "
           f"selector-based={selector} "
           f"({'blocking read precedes the cap' if reproduces else 'cap is examined before the loop can block'})")


def r05_r15_static() -> None:
    """R05/R15: STATIC shape checks. Neither EXECUTES the spikes.

    The executed evidence for both lives in the spike gates, run separately:
    `make -C spikes/deadlock check` rc=0 with DEAD-009 PASS, and
    `make -C spikes/stack check` rc=0 with the erased-local probe reported
    UNRESOLVED. See evidence/2026-09-10-r05-repair/ and -r15-repair/.

    What these two checks test is the SHAPE of the repair -- that the clear is
    deferred and that argument tags are read -- so a later edit that removes the
    repair is caught here even without a JVM.
    """
    dp = (ROOT / "spikes/deadlock/src/ghcjvm/deadlock/DeadlockPass.java").read_text(encoding="utf-8")
    marks_first = "SemanticPass.markOnly(" in dp
    clears_after = "clearInactiveAgainst" in dp
    # The clear must come AFTER the wait-resource fixed point, not before it.
    ordered = (marks_first and clears_after
               and dp.index("clearInactiveAgainst") > dp.index("for (WaitRecord w : world.waits())"))
    record("R05", "DOES NOT REPRO" if ordered else "REPRODUCES",
           f"markOnly={marks_first} deferred-clear={clears_after} "
           f"clear-after-wait-loop={ordered}; executed evidence in the deadlock spike gate")

    vf = (ROOT / "spikes/stack/src/jvmghc/spike/stack/Verifier.java").read_text(encoding="utf-8")
    # The defect was popping argument tags without reading them.
    reads_args = "if (pop(stk) == CLOSURE) closureConsumed = true;" in vf
    reports = "closure provenance erased through" in vf
    ok = reads_args and reports
    record("R15", "DOES NOT REPRO" if ok else "REPRODUCES",
           f"reads-argument-tags={reads_args} reports-unresolved={reports}; "
           f"executed evidence in the stack spike gate")


for fn in (r02_sanitizer, r03_status_overwrite, r08_network_policy,
           r01_group_liveness, r04_wall_cap, r05_r15_static):
    try:
        fn()
    except Exception as exc:                      # noqa: BLE001 - a probe failure is a result
        record(fn.__name__[:4].upper(), "PROBE ERROR", f"{type(exc).__name__}: {exc}")

print("\n--- summary ---")
for fid, verdict, _ in results:
    print(f"{fid}: {verdict}")
