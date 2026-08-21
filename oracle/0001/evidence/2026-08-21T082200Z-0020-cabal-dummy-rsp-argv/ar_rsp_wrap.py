#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Temp Darwin ar wrapper: expand Cabal @rsp then exec /usr/bin/ar.

Probe-only. BSD ar does not read Cabal @response files.
"""
from __future__ import annotations

import os
import sys
from pathlib import Path


def unescape(line: str) -> str:
    out: list[str] = []
    i = 0
    s = line.rstrip("\n")
    while i < len(s):
        if s[i] == "\\" and i + 1 < len(s):
            out.append(s[i + 1])
            i += 2
            continue
        out.append(s[i])
        i += 1
    return "".join(out)


def main() -> None:
    real = "/usr/bin/ar"
    expanded: list[str] = []
    for arg in sys.argv[1:]:
        if arg.startswith("@") and len(arg) > 1 and Path(arg[1:]).is_file():
            text = Path(arg[1:]).read_text(encoding="utf-8", errors="replace")
            expanded.extend(unescape(line) for line in text.splitlines() if line != "")
        else:
            expanded.append(arg)
    os.execv(real, [real, *expanded])


if __name__ == "__main__":
    main()
