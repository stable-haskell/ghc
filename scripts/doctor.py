#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import shutil
import sys

commands = ["git", "make", "python3", "nix", "grok"]
missing = []
for cmd in commands:
    path = shutil.which(cmd)
    print(f"{cmd:10} {path or 'MISSING'}")
    if path is None:
        missing.append(cmd)
print(f"python     {sys.version.split()[0]}")
if missing:
    print("\nGoal 0000 must provision or document missing commands through Nix/tooling; no global install shortcut is authorized.")
else:
    print("\nBootstrap command discovery passed; Goal 0000 must still pin and verify exact versions.")
