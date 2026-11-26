#!/nix/store/5pfmiyh5lgmrmpw97xvhkrayazl79l2z-python3-3.12.14/bin/python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""TEST ONLY post-frontend corruption; never a production-success route."""
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import time

signal.alarm(35)
supervisor = os.environ["PIPELINE_ACCEPT_C_SUPERVISOR"]
target = Path(os.environ["PIPELINE_ACCEPT_FAULT_TARGET"])
evidence = Path(os.environ["PIPELINE_ACCEPT_FAULT_EVIDENCE"])
argv = [supervisor, *sys.argv[1:]]
start = time.monotonic()
child = subprocess.Popen(argv)  # Inherit dedicated control stdin and both pipes.
try:
    status = child.wait(timeout=25)
finally:
    if child.poll() is None:
        child.terminate()  # Only this still-owned direct C supervisor.
        try:
            child.wait(timeout=5)
        except subprocess.TimeoutExpired:
            child.kill()
            child.wait(timeout=2)
if status == 0:
    before = target.read_bytes()
    assert before and b"pipelineFreshWorker" in before
    target.write_bytes(b'{"format":')
    evidence.write_text(json.dumps(dict(argv=argv, c_status=status, c_pid=child.pid,
                                        fresh_bytes_before=len(before),
                                        injected_hex=target.read_bytes().hex(),
                                        seconds=time.monotonic()-start)) + "\n")
raise SystemExit(status)
