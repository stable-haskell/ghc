#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import subprocess
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

def run(*args):
    return subprocess.run(args, cwd=ROOT, text=True, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL)

if run("git", "rev-parse", "--is-inside-work-tree").returncode != 0:
    print("not yet a Git repository; Goal 0000 must initialize master")
    raise SystemExit(0)

tag = run("git", "describe", "--tags", "--match", "review-*", "--abbrev=0")
if tag.returncode == 0:
    name = tag.stdout.strip()
    count = run("git", "rev-list", "--count", f"{name}..HEAD")
    # 2026-09-06 periodic review. This was `else -1`, and -1 satisfies neither
    # threshold below, so a failed rev-list printed "commits since review: -1"
    # and fell through to "review gate not yet due", exiting 0. The gate that
    # exists to stop feature work could pass HAVING MEASURED NOTHING -- the
    # same defect class this project keeps finding, in the gate that finds it.
    if count.returncode != 0:
        raise SystemExit(
            f"FAIL-CLOSED: cannot count commits since {name}; "
            "the review gate refuses to report a pass it did not measure")
    n = int(count.stdout.strip())
    print(f"last review tag: {name}")
    print(f"commits since review: {n}")
else:
    count = run("git", "rev-list", "--count", "HEAD")
    if count.returncode != 0:
        raise SystemExit(
            "FAIL-CLOSED: cannot count commits; the review gate refuses to "
            "report a pass it did not measure")
    n = int(count.stdout.strip())
    print("last review tag: none")
    print(f"commits in repository: {n}")
if n >= 50:
    raise SystemExit("REVIEW REQUIRED: stop feature work")
if n >= 45:
    print("review planning required before additional feature commits")
else:
    print("review gate not yet due")
