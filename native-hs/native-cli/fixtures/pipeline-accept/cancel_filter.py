#!/nix/store/5pfmiyh5lgmrmpw97xvhkrayazl79l2z-python3-3.12.14/bin/python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""TEST ONLY GHC -F preprocessor: prove real FE is in flight, then block."""
import os
from pathlib import Path
import signal
import time

signal.alarm(8)
record = Path(os.environ["PIPELINE_ACCEPT_CANCEL_RECORD"])
record.with_suffix(".filter-pid").write_text(str(os.getpid()))
record.with_suffix(".frontend-pid").write_text(str(os.getppid()))
os.write(2, b"pipeline cancellation fixture started\x00\xff\n")
record.write_text("real GHC frontend reached owned preprocessor\n")
time.sleep(7)
raise SystemExit(73)  # Failure if the caller never cancelled; never emit JSTG.
