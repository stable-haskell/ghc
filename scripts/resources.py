#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import os
import shutil
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

def fmt(n):
    if n is None:
        return "unknown"
    for unit in ["B", "KiB", "MiB", "GiB", "TiB"]:
        if n < 1024 or unit == "TiB":
            return f"{n:.1f} {unit}"
        n /= 1024

try:
    pages = os.sysconf("SC_PHYS_PAGES")
    page_size = os.sysconf("SC_PAGE_SIZE")
    memory = pages * page_size
except (ValueError, OSError, AttributeError):
    memory = None
usage = shutil.disk_usage(ROOT)
print(f"physical memory: {fmt(memory)}")
print(f"filesystem total: {fmt(usage.total)}")
print(f"filesystem used:  {fmt(usage.used)}")
print(f"filesystem free:  {fmt(usage.free)}")
print("default agent cap: 2 writers + 1 read-only reviewer")
print("default heavy jobs: 1")
print("soft/hard memory incidents: 70% / 88% of physical memory")
print("See docs/operations/RESOURCE-BUDGETS.md; Goal 0000 must measure and may lower caps.")
