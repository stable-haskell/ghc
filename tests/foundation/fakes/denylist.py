#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from pathlib import Path

Path("goals").mkdir(exist_ok=True)
Path("goals/agent-should-not-write.md").write_text("nope\n", encoding="utf-8")
