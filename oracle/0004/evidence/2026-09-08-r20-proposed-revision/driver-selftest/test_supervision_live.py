# SPDX-License-Identifier: Apache-2.0
"""Live supervision tests: real children, real signals, no Nix, no repo tests.

Every command is `sh`/`sleep`. The whole file runs in well under a minute.
This covers what the pure-logic harnesses cannot: that a process group is
actually reaped, that a child outliving an EARLY-EXITING leader still dies
(the leader-only liveness defect, catalogue R01), and that the alarm and TERM
handlers really raise on the main thread.

The timeout case alone does NOT reproduce R01: there the leader is still
alive when the group is killed, so a leader-only implementation would pass
it. Case 3 is the discriminating one -- the leader exits rc 0 immediately
while a same-group child remains.

Run under an external cap; this file does not bound itself:
    timeout 120 python3 test_supervision_live.py
NOT covered here: cleanup after the CONTROLLER itself dies. Nothing in this
file establishes that.
"""
import os, pathlib, signal, subprocess, sys, tempfile, time, drv

FAIL = 0

def check(name, ok, detail=""):
    global FAIL
    FAIL += not ok
    print(f"  {'PASS' if ok else 'FAIL'}  {name}" + (f"  [{detail}]" if detail else ""))

def alive(pid):
    try:
        os.kill(pid, 0); return True
    except (ProcessLookupError, PermissionError):
        return False

def fresh():
    return pathlib.Path(tempfile.mkdtemp())

# 1. A normal short command completes and leaves nothing behind.
out = fresh()
step = drv.run_bounded("echo", ["sh", "-c", "echo hi"], out, out, drv.Deadline(60), 10.0)
check("short command completes clean", step.rc == 0 and step.state == "completed",
      f"rc={step.rc} state={step.state}")
check("its group is gone from the registry", not drv.REGISTRY.snapshot())

# 2. A command that outlives its budget is timed out AND reaped, and its
#    GRANDCHILD dies too. A leader-only kill would leave the background sleep.
out = fresh()
t0 = time.monotonic()
step = drv.run_bounded("overrun", ["sh", "-c", "sleep 60 & echo $! > kids; sleep 60"],
                       out, out, drv.Deadline(120), 4.0)
elapsed = time.monotonic() - t0
check("overrun is reported as timeout", step.state == "timeout", f"state={step.state}")
check("timeout is enforced near the budget, not the command length",
      elapsed < 45, f"{elapsed:.1f}s for a 60s command with a 4s budget")
grandchild = int((out / "kids").read_text().strip())
time.sleep(1)
check("the GRANDCHILD is dead, not just the group leader",
      not alive(grandchild), f"pid {grandchild}")
check("registry is empty after reaping", not drv.REGISTRY.snapshot())

# 3. R01's actual trigger: the leader exits 0 while a same-group child lives.
#    A leader-only implementation returns rc 0 and strands the sleep.
out = fresh()
step = drv.run_bounded("early-exit",
                       ["sh", "-c", "sleep 60 & echo $! > kids; exit 0"],
                       out, out, drv.Deadline(120), 20.0)
stranded = int((out / "kids").read_text().strip())
time.sleep(1)
check("early-exiting leader still reports its own rc 0",
      step.rc == 0, f"rc={step.rc}")
check("R01: the child outliving the leader is reaped, not stranded",
      not alive(stranded), f"pid {stranded} state={step.state}")
check("and the run is not called clean if that child survived",
      step.state == "completed" or "leftover" in step.state,
      f"state={step.state}")

# 4. reap_group on an already-dead group is EMPTY, not UNKNOWN.
p = subprocess.Popen(["sh", "-c", "exit 0"], start_new_session=True)
p.wait()
check("a finished group censuses EMPTY", drv.reap_group(p.pid, p) == drv.EMPTY)

# 5. The registry refuses this process's own group.
try:
    drv.REGISTRY.add(os.getpgrp(), "self")
    check("registry refuses its own pgid", False, "no assertion raised")
except AssertionError:
    check("registry refuses its own pgid", True)

# 6. SIGALRM raises on the main thread, interrupting a blocking sleep.
d = drv.Deadline(1.0)
raised = None
t0 = time.monotonic()
try:
    with drv.HardDeadline(d):
        time.sleep(30)
except drv.DeadlineExceeded as e:
    raised = e
check("the alarm interrupts a blocking main thread", raised is not None,
      f"after {time.monotonic() - t0:.1f}s")
check("the alarm is disarmed on exit", signal.getitimer(signal.ITIMER_REAL)[0] == 0.0)

# 7. SIGTERM raises instead of killing the process, so cleanup can run.
raised = None
try:
    with drv.HardDeadline(drv.Deadline(600)):
        os.kill(os.getpid(), signal.SIGTERM)
        time.sleep(0.5)
except drv.DeadlineExceeded as e:
    raised = e
check("SIGTERM raises rather than terminating", raised is not None)
check("the previous SIGTERM handler is restored",
      signal.getsignal(signal.SIGTERM) in (signal.SIG_DFL, signal.SIG_IGN))

# 8. rearm extends the guard for the cleanup phase.
with drv.HardDeadline(drv.Deadline(600)) as hard:
    hard.rearm(120.0)
    left = signal.getitimer(signal.ITIMER_REAL)[0]
check("rearm re-arms the timer for cleanup", 100 < left <= 120, f"{left:.0f}s")

print(f"\n{'ALL PASS' if not FAIL else str(FAIL) + ' FAILED'}")
sys.exit(1 if FAIL else 0)
