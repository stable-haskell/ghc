#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Report ADR 0014 review clocks and enforce feature-stop when due.

Clocks (ADR 0014 §5 / wave plan G5):
  - per-module: plan at 45, stop at 50 (paths below; baseline WAVE0-CLOSE tip)
  - tree-wide: plan at 180, stop at 200 (commits since last review-* tag)
  - event: accepted-ADR change (docs/adr/) or interface-freeze path change
    since the last review-* tag requires a tree-wide review

AGENTS.md rule 5's old tree-wide 50 stop is superseded by the clocks above.
An active ``state/review-stop-waiver.json`` may waive only the *event-triggered*
stop (and the legacy message) so a periodic review can run in parallel with
feature work; numeric 50/200 stops are never waived.
"""
from __future__ import annotations

import json
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

# WAVE0-CLOSE-7a012aa4: "Per-module review clocks start at 7a012aa4".
MODULE_CLOCK_START = "7a012aa4"

# Code / gate modules counted toward the per-module 50. Evidence trees
# (oracle/) are deliberately excluded — they are not code modules under ADR 0014.
MODULES: tuple[tuple[str, str], ...] = (
    ("jvm/rts", "jvm/rts"),
    ("jvm/compiler", "jvm/compiler"),
    ("frontend", "frontend"),
    ("jstg2", "jstg2"),
    ("primops", "primops"),
    ("conformance", "conformance"),
    ("scripts", "scripts"),
    ("tests", "tests"),
)

INTERFACE_FREEZE_PATHS: tuple[str, ...] = (
    "docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md",
    "docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md",
    "docs/testing/GOAL-0023-FREEZE.md",
    "docs/testing/GOAL-0024-FREEZE.md",
)

WAIVER_PATH = ROOT / "state" / "review-stop-waiver.json"

MODULE_STOP = 50
MODULE_PLAN = 45
TREE_STOP = 200
TREE_PLAN = 180


def run(*args: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        args,
        cwd=ROOT,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
    )


def rev_count(rev_range: str, *pathspecs: str) -> int:
    args = ["git", "rev-list", "--count", rev_range]
    if pathspecs:
        args.append("--")
        args.extend(pathspecs)
    proc = run(*args)
    if proc.returncode != 0:
        raise SystemExit(
            f"FAIL-CLOSED: cannot count commits for {rev_range!r} "
            f"pathspecs={pathspecs!r}; the review gate refuses to report a "
            "pass it did not measure"
        )
    return int(proc.stdout.strip() or "0")


def load_waiver() -> dict | None:
    if not WAIVER_PATH.is_file():
        return None
    try:
        data = json.loads(WAIVER_PATH.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        raise SystemExit(
            f"FAIL-CLOSED: cannot read {WAIVER_PATH.relative_to(ROOT)}: {exc}"
        ) from exc
    if not data.get("active"):
        return None
    return data


def waiver_still_active(waiver: dict, last_tag: str | None) -> bool:
    """Expire when a review-* tag newer than the waived baseline exists."""
    since = waiver.get("since_review_tag") or "review-1421"
    if last_tag is None:
        return True
    if last_tag == since:
        return True
    # Any other review-* tag means the parallel review closed.
    return False


def event_triggers(since_tag: str) -> list[str]:
    hits: list[str] = []
    adr_n = rev_count(f"{since_tag}..HEAD", "docs/adr")
    if adr_n:
        hits.append(f"accepted-ADR path docs/adr/ ({adr_n} commits)")
    for path in INTERFACE_FREEZE_PATHS:
        n = rev_count(f"{since_tag}..HEAD", path)
        if n:
            hits.append(f"interface-freeze {path} ({n} commits)")
    return hits


def main() -> int:
    if run("git", "rev-parse", "--is-inside-work-tree").returncode != 0:
        print("not yet a Git repository; Goal 0000 must initialize master")
        return 0

    tag_proc = run("git", "describe", "--tags", "--match", "review-*", "--abbrev=0")
    if tag_proc.returncode == 0:
        last_tag = tag_proc.stdout.strip()
        tree_n = rev_count(f"{last_tag}..HEAD")
        print(f"last review tag: {last_tag}")
        print(f"commits since review (tree-wide): {tree_n}")
        since_for_events = last_tag
        module_range = f"{MODULE_CLOCK_START}..HEAD"
        # If the module clock start is not an ancestor (shallow / odd clone),
        # fall back to the last review tag so we still measure something.
        if run("git", "merge-base", "--is-ancestor", MODULE_CLOCK_START, "HEAD").returncode != 0:
            module_range = f"{last_tag}..HEAD"
            print(
                f"module clock baseline {MODULE_CLOCK_START} not an ancestor; "
                f"using {last_tag}"
            )
        else:
            print(f"module clock baseline: {MODULE_CLOCK_START}")
    else:
        last_tag = None
        tree_n = rev_count("HEAD")
        print("last review tag: none")
        print(f"commits in repository (tree-wide): {tree_n}")
        since_for_events = None
        module_range = "HEAD"

    module_counts: list[tuple[str, int]] = []
    for name, path in MODULES:
        if last_tag is None and module_range == "HEAD":
            n = rev_count("HEAD", path)
        else:
            n = rev_count(module_range, path)
        module_counts.append((name, n))
        print(f"module {name}: {n} commits")

    events = event_triggers(since_for_events) if since_for_events else []
    if events:
        print("event triggers since last review:")
        for e in events:
            print(f"  - {e}")
    else:
        print("event triggers since last review: none")

    waiver = load_waiver()
    if waiver and not waiver_still_active(waiver, last_tag):
        print(
            f"review-stop waiver present but expired "
            f"(last tag {last_tag} != since_review_tag "
            f"{waiver.get('since_review_tag')}); ignoring"
        )
        waiver = None
    if waiver:
        print(
            "review-stop waiver ACTIVE "
            f"(decision {waiver.get('decision_ref', '?')}; "
            f"expires when next review-* tag after "
            f"{waiver.get('since_review_tag', 'review-1421')} is created)"
        )

    hard_reasons: list[str] = []
    soft_reasons: list[str] = []

    if tree_n >= TREE_STOP:
        hard_reasons.append(
            f"tree-wide {tree_n} >= {TREE_STOP} (ADR 0014)"
        )
    elif tree_n >= TREE_PLAN:
        print(
            f"review planning required: tree-wide {tree_n} >= {TREE_PLAN}"
        )

    for name, n in module_counts:
        if n >= MODULE_STOP:
            hard_reasons.append(
                f"module {name} {n} >= {MODULE_STOP} (ADR 0014)"
            )
        elif n >= MODULE_PLAN:
            print(
                f"review planning required: module {name} {n} >= {MODULE_PLAN}"
            )

    if events:
        msg = "event-triggered tree-wide review due (ADR 0014)"
        if waiver:
            soft_reasons.append(msg)
        else:
            hard_reasons.append(msg)

    if hard_reasons:
        for r in hard_reasons:
            print(f"REVIEW REQUIRED: {r}", file=sys.stderr)
        print("REVIEW REQUIRED: stop feature work", file=sys.stderr)
        return 1

    if soft_reasons:
        for r in soft_reasons:
            print(f"REVIEW DUE (waived — parallel review): {r}")
        print(
            "feature-stop waived; periodic review runs in parallel "
            "(state/review-stop-waiver.json)"
        )
        return 0

    if tree_n < TREE_PLAN and all(n < MODULE_PLAN for _, n in module_counts):
        print("review gate not yet due")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
