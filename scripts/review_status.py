#!/usr/bin/env python3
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
    n = int(count.stdout.strip()) if count.returncode == 0 else -1
    print(f"last review tag: {name}")
    print(f"commits since review: {n}")
else:
    count = run("git", "rev-list", "--count", "HEAD")
    n = int(count.stdout.strip()) if count.returncode == 0 else 0
    print("last review tag: none")
    print(f"commits in repository: {n}")
if n >= 50:
    raise SystemExit("REVIEW REQUIRED: stop feature work")
if n >= 45:
    print("review planning required before additional feature commits")
    print("reserved: review-146 (Goal 0020; 50-commit gate after review-96)")
else:
    print("review gate not yet due")
