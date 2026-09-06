#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Every module that pins LIVE_SHA must pin the digest of the file LIVE names.

Demonstration of the guard proposed in FINDING.md. NOT wired into any target:
it is red today by 33 violations, and arming a red gate is the operator's call.

Usage:  python3 check_live_sha.py [repo-root]
Exit:   0 = every LIVE_SHA agrees with its file; 1 = at least one is stale.
"""
from __future__ import annotations
import hashlib, re, subprocess, sys
from pathlib import Path

LIVE_RE = re.compile(r'^LIVE\s*=\s*ROOT\s*/\s*"([^"]+)"', re.M)
SHA_RE = re.compile(r'^LIVE_SHA\s*=\s*\(?\s*\n?\s*"([0-9a-f]{64})"', re.M)


def main(root: Path) -> int:
    out = subprocess.run(["git", "-C", str(root), "ls-files", "tests/provenance/test_*.py"],
                         capture_output=True, text=True).stdout.split()
    checked = stale = 0
    digests: dict[str, str] = {}
    for rel in out:
        text = (root / rel).read_text(encoding="utf-8", errors="replace")
        m_live, m_sha = LIVE_RE.search(text), SHA_RE.search(text)
        if not (m_live and m_sha):
            continue          # a module pinning nothing is not a violation
        target = root / m_live.group(1)
        if not target.is_file():
            print(f"MISSING {rel}: LIVE names {m_live.group(1)}, absent")
            stale += 1
            continue
        if m_live.group(1) not in digests:
            digests[m_live.group(1)] = hashlib.sha256(target.read_bytes()).hexdigest()
        actual = digests[m_live.group(1)]
        checked += 1
        if m_sha.group(1) != actual:
            stale += 1
            print(f"STALE {rel}\n      pins {m_sha.group(1)}\n      file {actual}")
    print(f"\nchecked={checked} stale={stale}")
    return 1 if stale else 0


if __name__ == "__main__":
    raise SystemExit(main(Path(sys.argv[1] if len(sys.argv) > 1 else ".").resolve()))
