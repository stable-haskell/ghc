# SPDX-License-Identifier: Apache-2.0
import os, signal, sys, tempfile, time
from pathlib import Path
sys.path.insert(0, "scripts")
from agent_supervisor import run_supervised, process_group_alive
with tempfile.TemporaryDirectory() as tmp:
    p = Path(tmp)
    t0 = time.monotonic()
    r = run_supervised(
        argv=[sys.executable, "-c",
              "import subprocess,sys;subprocess.Popen([sys.executable,'-c','import time;time.sleep(30)']);sys.exit(0)"],
        cwd=p, env={"PATH": "/bin:/usr/bin"},
        stdout_path=p/"o.log", stderr_path=p/"e.log",
        wall_seconds=20, no_output_seconds=20, max_processes=8, max_log_bytes=1<<20)
    el = time.monotonic()-t0
    pid = r.child_pid
    alive = process_group_alive(pid)
    try: os.killpg(pid, 0); killalive = True
    except (ProcessLookupError, PermissionError): killalive = False
    print(f"exit_code={r.exit_code} stop_reason={r.stop_reason} elapsed={el:.2f}s")
    print(f"group_cleanup_proven={r.group_cleanup_proven}")
    print(f"after return: process_group_alive={alive} killpg(0)-alive={killalive}")
    print("VERDICT:", "ORPHAN SURVIVES" if killalive else "group cleaned before return")
    try: os.killpg(pid, signal.SIGKILL)
    except Exception: pass
