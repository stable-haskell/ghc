# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §7.4: oracle order, checked from git history.

Every commit after the commit that added `docs/testing/GOAL-0005-FREEZE.md`
and that changes a lowering path carries `Goal-0005-Category:` trailers. No
commit names an id that no committed program has at that commit. A program's
adding commit is the commit that adds its `EXPECT` (a negative case) or its
`-O0` expected output (a positive program), as freeze §7.4 defines it. A
program whose adding commit is not an ancestor of every commit naming its id,
or that was added in a commit that also changed a lowering path, is uncounted.
In this repository the counted programs number at least 60 positive and at
least 25 negative (freeze §7.2, §7.3).

`order_report(repo)` computes this for any repository, so the controls run it
on small synthetic repositories: a commit without a trailer, and a commit
naming an id before its program exists, each produce a failure.

Declared bounds (freeze §7.4): a `none` trailer on a lowering change is visible
only to review; a run on uncommitted local state is not visible in git.

Optional timing: set `ORDER_REPORT_TIMING=1` to print phase timings and
ancestry-query counts on stderr. Default unit tests do not set the flag
and do not require it.

Ancestry (`A` ancestor of `B`) is answered from one `git rev-list --parents`
map, matching `git merge-base --is-ancestor` without per-pair subprocesses.
"""
from __future__ import annotations

import json
import os
import re
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path
from typing import Callable

ROOT = Path(__file__).resolve().parents[2]
FREEZE = "docs/testing/GOAL-0005-FREEZE.md"
LOWERING = ("jvm/", "frontend/", "jstg2/", "scripts/ghc_jvm.py", "scripts/goal0005_classify.py",
            "scripts/goal0005_audit.py")
TOOLS_ONLY = ("scripts/goal0005_classify.py", "scripts/goal0005_audit.py")
CORPUS = "oracle/0005/corpus/"
EXPECTED = "oracle/0005/expected/"
TRAILER = re.compile(r"^Goal-0005-Category:\s*(.+)$", re.M)
ID = re.compile(r"\b[PN]\d{2}\b")


def git(repo: Path, *args: str) -> str:
    return subprocess.run(["git", *args], cwd=repo, capture_output=True, text=True, check=True, timeout=120).stdout


def _timing_enabled() -> bool:
    return os.environ.get("ORDER_REPORT_TIMING", "") not in ("", "0", "false", "False")


class _PhaseTimer:
    """Accumulate wall times and ancestry-query counts when timing is on."""

    def __init__(self) -> None:
        self.enabled = _timing_enabled()
        self.t0 = time.perf_counter()
        self.phases: dict[str, float] = {}
        self.merge_base_calls = 0
        self.merge_base_secs = 0.0
        self.path_at_calls = 0
        self.path_at_secs = 0.0

    def add(self, name: str, seconds: float) -> None:
        if self.enabled:
            self.phases[name] = self.phases.get(name, 0.0) + seconds

    def emit(self) -> None:
        if not self.enabled:
            return
        total = time.perf_counter() - self.t0
        lines = [
            f"order_report timing: wall_total_s={total:.3f}",
            f"  commits_since_freeze_s={self.phases.get('commits_since_freeze', 0.0):.3f}",
            f"  ancestry_map_s={self.phases.get('ancestry_map', 0.0):.3f}",
            f"  walk_oracle_path_at_s={self.phases.get('walk_oracle', 0.0):.3f}"
            f" path_at_calls={self.path_at_calls} path_at_s={self.path_at_secs:.3f}",
            f"  merge_base_known_loop_s={self.phases.get('merge_base_known', 0.0):.3f}",
            f"  merge_base_uncounted_loop_s={self.phases.get('merge_base_uncounted', 0.0):.3f}",
            f"  ancestry_queries={self.merge_base_calls} ancestry_query_s={self.merge_base_secs:.3f}",
            f"  counted_summary_s={self.phases.get('counted_summary', 0.0):.3f}",
        ]
        print("\n".join(lines), file=sys.stderr, flush=True)


def commits_since_freeze(repo: Path) -> list[dict]:
    added = git(repo, "log", "--diff-filter=A", "--format=%H", "--", FREEZE).split()
    if not added:
        raise AssertionError(f"no commit adds {FREEZE}")
    base = added[-1]
    out = []
    for sha in git(repo, "rev-list", "--reverse", f"{base}..HEAD").split():
        body = git(repo, "show", "-s", "--format=%B", sha)
        paths = [p for p in git(repo, "show", "--format=", "--name-only", sha).splitlines() if p]
        out.append({"sha": sha, "body": body, "paths": paths})
    return out


def path_at(repo: Path, sha: str, path: str, timer: _PhaseTimer | None = None) -> str | None:
    """File text at `sha`, or None if the path is absent (deleted in that commit)."""
    t0 = time.perf_counter() if timer and timer.enabled else None
    probe = subprocess.run(["git", "cat-file", "-e", f"{sha}:{path}"], cwd=repo,
                           capture_output=True, timeout=120)
    if probe.returncode != 0:
        if timer and timer.enabled and t0 is not None:
            timer.path_at_calls += 1
            timer.path_at_secs += time.perf_counter() - t0
        return None
    text = git(repo, "show", f"{sha}:{path}")
    if timer and timer.enabled and t0 is not None:
        timer.path_at_calls += 1
        timer.path_at_secs += time.perf_counter() - t0
    return text


def _load_parent_map(repo: Path) -> dict[str, tuple[str, ...]]:
    """One `git rev-list --parents HEAD` pass → commit → parents."""
    parents: dict[str, tuple[str, ...]] = {}
    for line in git(repo, "rev-list", "--parents", "HEAD").splitlines():
        parts = line.split()
        if parts:
            parents[parts[0]] = tuple(parts[1:])
    return parents


def _make_is_ancestor(
    parents: dict[str, tuple[str, ...]], timer: _PhaseTimer | None = None,
) -> Callable[[str, str], bool]:
    """Predicate matching `git merge-base --is-ancestor anc desc` (incl. anc == desc)."""
    cache: dict[tuple[str, str], bool] = {}

    def is_ancestor(anc: str, desc: str) -> bool:
        t0 = time.perf_counter() if timer and timer.enabled else None
        key = (anc, desc)
        hit = cache.get(key)
        if hit is not None:
            found = hit
        elif anc == desc:
            found = True
            cache[key] = True
        else:
            seen: set[str] = set()
            stack = [desc]
            found = False
            while stack:
                cur = stack.pop()
                if cur == anc:
                    found = True
                    break
                if cur in seen:
                    continue
                seen.add(cur)
                stack.extend(parents.get(cur, ()))
            cache[key] = found
        if timer and timer.enabled and t0 is not None:
            timer.merge_base_calls += 1
            timer.merge_base_secs += time.perf_counter() - t0
        return found

    return is_ancestor


def order_report(repo: Path) -> dict:
    """failures (fail the test) and uncounted programs (listed, not failures)."""
    timer = _PhaseTimer()
    failures: list[str] = []
    uncounted: set[str] = set()
    t = time.perf_counter()
    commits = commits_since_freeze(repo)
    timer.add("commits_since_freeze", time.perf_counter() - t)
    t = time.perf_counter()
    is_ancestor = _make_is_ancestor(_load_parent_map(repo), timer)
    timer.add("ancestry_map", time.perf_counter() - t)
    programs_at: dict[str, str] = {}          # program -> adding commit
    program_ids: dict[str, str] = {}          # program -> id
    naming: dict[str, list[str]] = {}         # id -> commits naming it
    for c in commits:
        t_walk = time.perf_counter()
        lowering = [p for p in c["paths"] if p.startswith(LOWERING)]
        oracle = [p for p in c["paths"] if p.startswith((CORPUS, EXPECTED))]
        for p in oracle:
            if p.startswith(CORPUS) and p.endswith("/CATEGORY"):
                program = p[len(CORPUS):].split("/")[0]
                text = path_at(repo, c["sha"], p, timer)
                if text is None:
                    continue
                program_ids[program] = text.strip()
            elif p.startswith(CORPUS) and p.endswith("/EXPECT"):
                if path_at(repo, c["sha"], p, timer) is None:
                    continue
                programs_at.setdefault(p[len(CORPUS):].split("/")[0], c["sha"])
            elif p.startswith(EXPECTED) and p.endswith("-O0.out"):
                if path_at(repo, c["sha"], p, timer) is None:
                    continue
                programs_at.setdefault(p[len(EXPECTED):-len("-O0.out")], c["sha"])
        if lowering and oracle:
            for p in oracle:
                rest = p[len(CORPUS):] if p.startswith(CORPUS) else p[len(EXPECTED):]
                uncounted.add(rest.split("/")[0].split("-O")[0])
        if not lowering:
            timer.add("walk_oracle", time.perf_counter() - t_walk)
            continue
        trailers = TRAILER.findall(c["body"])
        if not trailers:
            failures.append(f"{c['sha'][:8]}: changes {lowering[0]} without a Goal-0005-Category trailer")
            timer.add("walk_oracle", time.perf_counter() - t_walk)
            continue
        if all(p.startswith(TOOLS_ONLY) for p in lowering):
            timer.add("walk_oracle", time.perf_counter() - t_walk)
            continue
        ids = {i for t in trailers for i in ID.findall(t)}
        if not ids and not any(t.strip().startswith("none") for t in trailers):
            failures.append(f"{c['sha'][:8]}: trailer names no id and is not 'none'")
        timer.add("walk_oracle", time.perf_counter() - t_walk)
        t_mb = time.perf_counter()
        known = {program_ids[p] for p, sha in programs_at.items()
                 if is_ancestor(sha, c["sha"])}
        timer.add("merge_base_known", time.perf_counter() - t_mb)
        for i in sorted(ids):
            naming.setdefault(i, []).append(c["sha"])
            if i not in known:
                failures.append(f"{c['sha'][:8]}: names {i}, which no committed program has at that commit")
    t = time.perf_counter()
    for program, sha in programs_at.items():
        pid = program_ids.get(program)
        for named in naming.get(pid, []):
            if not is_ancestor(sha, named):
                uncounted.add(program)
    timer.add("merge_base_uncounted", time.perf_counter() - t)
    t = time.perf_counter()
    counted = {program: pid for program, pid in program_ids.items() if program in programs_at and program not in uncounted}
    report = {"failures": failures, "uncounted": sorted(uncounted),
            "counted_positive": sum(1 for pid in counted.values() if pid.startswith("P")),
            "counted_negative": sum(1 for pid in counted.values() if pid.startswith("N"))}
    timer.add("counted_summary", time.perf_counter() - t)
    timer.emit()
    return report


class SyntheticRepo:
    def __init__(self, tmp: Path):
        self.path = tmp
        git(tmp, "init", "-q", "-b", "master")
        git(tmp, "config", "user.name", "t")
        git(tmp, "config", "user.email", "t@example.invalid")
        self.commit({FREEZE: "freeze\n"}, "add freeze")

    def commit(self, files: dict[str, str], message: str) -> str:
        for rel, text in files.items():
            p = self.path / rel
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text(text)
            git(self.path, "add", rel)
        git(self.path, "commit", "-q", "-m", message)
        return git(self.path, "rev-parse", "HEAD").strip()


class OrderTest(unittest.TestCase):
    def test_this_repository_meets_the_order_rule(self) -> None:
        report = order_report(ROOT)
        self.assertEqual(report["failures"], [], json.dumps(report, indent=1))
        self.assertGreaterEqual(report["counted_positive"], 60, json.dumps(report, indent=1))
        self.assertGreaterEqual(report["counted_negative"], 30, json.dumps(report, indent=1))

    def test_a_lowering_commit_without_a_trailer_fails(self) -> None:
        """Control."""
        with tempfile.TemporaryDirectory() as tmp:
            repo = SyntheticRepo(Path(tmp))
            repo.commit({"jvm/X.java": "x\n"}, "change lowering")
            self.assertTrue(any("without a Goal-0005-Category trailer" in f for f in order_report(repo.path)["failures"]))

    def test_naming_an_id_before_its_program_fails(self) -> None:
        """Control."""
        with tempfile.TemporaryDirectory() as tmp:
            repo = SyntheticRepo(Path(tmp))
            repo.commit({"jvm/X.java": "x\n"}, "lower P03\n\nGoal-0005-Category: P03")
            self.assertTrue(any("names P03" in f for f in order_report(repo.path)["failures"]))

    def test_a_program_committed_first_is_counted(self) -> None:
        """Control: the passing shape."""
        with tempfile.TemporaryDirectory() as tmp:
            repo = SyntheticRepo(Path(tmp))
            repo.commit({CORPUS + "p03a/CATEGORY": "P03\n", EXPECTED + "p03a-O0.out": "1\n"}, "add p03a")
            repo.commit({"jvm/X.java": "x\n"}, "lower P03\n\nGoal-0005-Category: P03")
            report = order_report(repo.path)
            self.assertEqual((report["failures"], report["uncounted"]), ([], []))

    def test_outputs_after_the_lowering_commit_leave_the_program_uncounted(self) -> None:
        """Control: the adding commit is the outputs' commit, not the CATEGORY's."""
        with tempfile.TemporaryDirectory() as tmp:
            repo = SyntheticRepo(Path(tmp))
            repo.commit({CORPUS + "p03c/CATEGORY": "P03\n"}, "category first")
            repo.commit({"jvm/X.java": "x\n"}, "lower P03\n\nGoal-0005-Category: P03")
            repo.commit({EXPECTED + "p03c-O0.out": "1\n", EXPECTED + "p03c-O1.out": "1\n"}, "outputs after")
            report = order_report(repo.path)
            self.assertIn("p03c", report["uncounted"])
            self.assertEqual(report["counted_positive"], 0)

    def test_a_negative_committed_with_its_expect_first_is_counted(self) -> None:
        """Control: the passing shape for a negative case."""
        with tempfile.TemporaryDirectory() as tmp:
            repo = SyntheticRepo(Path(tmp))
            repo.commit({CORPUS + "n01a/CATEGORY": "N01\n", CORPUS + "n01a/EXPECT": "{}\n"}, "add n01a")
            repo.commit({"jvm/X.java": "x\n"}, "refuse N01\n\nGoal-0005-Category: N01")
            report = order_report(repo.path)
            self.assertEqual((report["failures"], report["uncounted"], report["counted_negative"]), ([], [], 1))

    def test_a_program_added_with_a_lowering_change_is_uncounted(self) -> None:
        """Control."""
        with tempfile.TemporaryDirectory() as tmp:
            repo = SyntheticRepo(Path(tmp))
            repo.commit({CORPUS + "p03b/CATEGORY": "P03\n", "jvm/X.java": "x\n"},
                        "mixed\n\nGoal-0005-Category: P03")
            self.assertIn("p03b", order_report(repo.path)["uncounted"])


if __name__ == "__main__":
    unittest.main()
