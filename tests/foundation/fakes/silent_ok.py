#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Exit 0 without writing a report. Default-report path for R08."""
from __future__ import annotations

from pathlib import Path

scratch = Path("tests/foundation/agent-scratch")
scratch.mkdir(parents=True, exist_ok=True)
(scratch / "ok.txt").write_text("ok\n", encoding="utf-8")
