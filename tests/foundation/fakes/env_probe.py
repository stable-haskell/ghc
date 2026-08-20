#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
import json
import os
from pathlib import Path

keys = [
    "GITHUB_TOKEN",
    "OPENAI_API_KEY",
    "SSH_AUTH_SOCK",
    "AWS_SECRET_ACCESS_KEY",
    "XAI_API_KEY",
]
present = {k: (k in os.environ) for k in keys}
payload = json.dumps(present)
scratch = Path("tests/foundation/agent-scratch")
scratch.mkdir(parents=True, exist_ok=True)
(scratch / "env.json").write_text(payload, encoding="utf-8")
report = os.environ.get("GHC_JVM_AGENT_REPORT")
if report:
    Path(report).parent.joinpath("env.json").write_text(payload, encoding="utf-8")
