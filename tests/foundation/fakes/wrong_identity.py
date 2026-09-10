#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

# R03 reproducer: a schema-valid report carrying another run's identity.
# The runner must not treat it as evidence about THIS run.
import json
import os
from pathlib import Path

scratch = Path("tests/foundation/agent-scratch")
scratch.mkdir(parents=True, exist_ok=True)
(scratch / "ok.txt").write_text("ok\n", encoding="utf-8")
report = {
    "schema_version": 1,
    "run_id": "t-someoneelsesrun",
    "goal_id": "0000",
    "role": "bounded-implementer",
    "base_commit": "unknownunknown",
    "final_commit": None,
    "status": "completed",
    "summary": "a schema-valid report that belongs to a different run entirely",
    "observations": [{"kind": "result", "text": "scratch written", "evidence": []}],
    "hypotheses": [],
    "files_changed": ["tests/foundation/agent-scratch/ok.txt"],
    "commands": [{"argv": ["success.py"], "exit_code": 0}],
    "tests": [{"id": "scratch", "status": "passed"}],
    "artifacts": [],
    "resources": {
        "wall_seconds": 0.1,
        "peak_rss_bytes": None,
        "disk_delta_bytes": None,
        "max_processes": 1,
        "log_bytes": 0,
        "model_tokens": None,
    },
    "scope_check": {
        "within_allowlist": True,
        "denylist_untouched": True,
        "credentials_unavailable": True,
        "network_compliant": True,
    },
    "known_defects": [],
    "uncertainty": [],
    "review_points": [],
    "children_active": False,
}
Path(os.environ["GHC_JVM_AGENT_REPORT"]).write_text(
    json.dumps(report, indent=2) + "\n", encoding="utf-8"
)
