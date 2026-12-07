# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for scripts/fleet_harvest.py.

Uses real temporary ``git init -b master`` repositories and drives the
real ``fleet_harvest.py`` CLI as a subprocess (bounded timeouts):

* Positive (+): clean multi-branch harvest with worktree/branch
  cleanup, dry-run purity, empty-batch and already-merged (noop)
  boundary safety.
* Negative (-): placeholder and empty commit-subject refusal, verify
  exit-code failure rollback, verify timeout rollback, fail-closed
  invalid inputs.
* Regression: merge-conflict rollback preserves prior clean harvests
  and restores the exact ``pre_sha`` (file bytes included).
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HARVEST = ROOT / "scripts" / "fleet_harvest.py"

GIT_TIMEOUT = 60
HARVEST_TIMEOUT = 180


def git_ok(repo: Path, *args: str) -> str:
    """Run git, assert success, return stripped stdout."""
    proc = subprocess.run(
        ["git"] + list(args), cwd=str(repo), capture_output=True,
        text=True, timeout=GIT_TIMEOUT)
    assert proc.returncode == 0, "git failed: " + " ".join(args) + "\n" + proc.stderr
    return proc.stdout.strip()


def make_repo() -> Path:
    """Fresh git repo on master with user config and one base commit."""
    tmp = Path(tempfile.mkdtemp(prefix="fleet-harvest-"))
    repo = tmp / "repo"
    repo.mkdir()
    try:
        git_ok(repo, "init", "-b", "master")
    except AssertionError:
        git_ok(repo, "init")
        git_ok(repo, "checkout", "-b", "master")
    git_ok(repo, "config", "user.email", "test@example.com")
    git_ok(repo, "config", "user.name", "Harvest Test")
    git_ok(repo, "config", "commit.gpgsign", "false")
    (repo / "base.txt").write_text("base\n", encoding="utf-8")
    git_ok(repo, "add", "base.txt")
    git_ok(repo, "commit", "-m", "initial base commit")
    return repo


def commit_file(repo: Path, name: str, content: str, subject: str,
                allow_empty: bool = False) -> None:
    """Write file, stage it, commit with subject."""
    (repo / name).write_text(content, encoding="utf-8")
    git_ok(repo, "add", name)
    if allow_empty:
        git_ok(repo, "commit", "--allow-empty-message", "-m", subject)
    else:
        git_ok(repo, "commit", "-m", subject)


def make_branch(repo: Path, branch: str, files: dict[str, str],
                subject: str, allow_empty: bool = False) -> None:
    """Create branch from master with one commit adding files."""
    git_ok(repo, "checkout", "-b", branch)
    for name, content in files.items():
        (repo / name).write_text(content, encoding="utf-8")
        git_ok(repo, "add", name)
    if allow_empty:
        git_ok(repo, "commit", "--allow-empty-message", "-m", subject)
    else:
        git_ok(repo, "commit", "-m", subject)
    git_ok(repo, "checkout", "master")


def attach_worktree(repo: Path, branch: str, dirname: str) -> Path:
    """Attach an extra worktree hosting an existing branch."""
    path = repo.parent / dirname
    git_ok(repo, "worktree", "add", str(path), branch)
    return path


def write_state(path: Path, slots: list) -> Path:
    """Write a harvester state file with the given slots."""
    path.write_text(json.dumps({"slots": slots}), encoding="utf-8")
    return path


def run_harvest(repo: Path, *extra: str) -> subprocess.CompletedProcess:
    """Run the real harvester CLI against repo; bounded timeout."""
    return subprocess.run(
        [sys.executable, str(HARVEST), "--repo", str(repo)] + list(extra),
        capture_output=True, text=True, timeout=HARVEST_TIMEOUT)


def report_of(proc: subprocess.CompletedProcess) -> dict:
    """Parse stdout JSON; fail the test when stdout is not pure JSON."""
    try:
        return json.loads(proc.stdout)
    except ValueError:
        raise AssertionError(
            "harvester stdout is not JSON\nrc=" + str(proc.returncode) +
            "\nstdout=" + proc.stdout[-2000:] +
            "\nstderr=" + proc.stderr[-2000:])


def result_by_branch(report: dict, branch: str) -> dict:
    """Fetch one slot result; fail when missing."""
    for item in report.get("results", []):
        if item.get("branch") == branch:
            return item
    raise AssertionError("no result for branch " + branch +
                         " in " + json.dumps(report))


PASS_CMD = [sys.executable, "-c", "import sys; sys.exit(0)"]
FAIL_CMD = [sys.executable, "-c",
            "import sys; sys.stderr.write('boom-tail-marker'); "
            "sys.exit(3)"]


class PositiveHarvestTest(unittest.TestCase):
    """Positive (+) cases: real merges land and cleanup is complete."""

    def setUp(self) -> None:
        self.repo = make_repo()
        self.addCleanup(shutil.rmtree, self.repo.parent, True)

    def test_clean_multi_branch_harvest(self) -> None:
        """Two completed slots merge; worktrees and branches vanish."""
        make_branch(self.repo, "wt-b2-alpha", {"alpha.txt": "alpha\n"},
                    "feat: add alpha output")
        make_branch(self.repo, "wt-b2-beta", {"beta.txt": "beta\n"},
                    "feat: add beta output")
        wt_alpha = attach_worktree(self.repo, "wt-b2-alpha", "wt-alpha")
        wt_beta = attach_worktree(self.repo, "wt-b2-beta", "wt-beta")
        state = write_state(self.repo.parent / "state.json", [
            {"branch": "wt-b2-alpha", "status": "completed",
             "verify_cmd": PASS_CMD},
            {"branch": "wt-b2-beta", "status": "completed",
             "verify_cmd": PASS_CMD},
        ])
        proc = run_harvest(self.repo, "--state-file", str(state),
                           "--skip-dashboards")
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        report = report_of(proc)
        self.assertEqual(report["harvested"],
                         ["wt-b2-alpha", "wt-b2-beta"])
        for branch in ("wt-b2-alpha", "wt-b2-beta"):
            item = result_by_branch(report, branch)
            self.assertEqual(item["status"], "harvested")
            self.assertEqual(item.get("verify"), "passed")
        self.assertEqual((self.repo / "alpha.txt").read_text(), "alpha\n")
        self.assertEqual((self.repo / "beta.txt").read_text(), "beta\n")
        branches = git_ok(self.repo, "branch", "--list")
        self.assertNotIn("wt-b2-alpha", branches)
        self.assertNotIn("wt-b2-beta", branches)
        self.assertFalse(wt_alpha.exists())
        self.assertFalse(wt_beta.exists())
        worktrees = git_ok(self.repo, "worktree", "list")
        self.assertNotIn("wt-alpha", worktrees)
        self.assertNotIn("wt-beta", worktrees)

    def test_explicit_branch_flags_harvest(self) -> None:
        """Repeatable --branch works without any state file."""
        make_branch(self.repo, "wt-b2-solo", {"solo.txt": "solo\n"},
                    "feat: solo change")
        proc = run_harvest(self.repo, "--branch", "wt-b2-solo",
                           "--skip-dashboards")
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        report = report_of(proc)
        self.assertEqual(result_by_branch(report, "wt-b2-solo")["status"],
                         "harvested")
        self.assertEqual((self.repo / "solo.txt").read_text(), "solo\n")

    def test_dry_run_changes_nothing(self) -> None:
        """Dry-run reports would_harvest without moving HEAD or branches."""
        make_branch(self.repo, "wt-b2-dry", {"dry.txt": "dry\n"},
                    "feat: dry change")
        before = git_ok(self.repo, "rev-parse", "HEAD")
        state = write_state(self.repo.parent / "dry.json", [
            {"branch": "wt-b2-dry", "status": "completed"}])
        proc = run_harvest(self.repo, "--state-file", str(state),
                           "--skip-dashboards", "--dry-run")
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        report = report_of(proc)
        self.assertTrue(report["dry_run"])
        self.assertEqual(result_by_branch(report, "wt-b2-dry")["status"],
                         "would_harvest")
        self.assertEqual(git_ok(self.repo, "rev-parse", "HEAD"), before)
        self.assertFalse((self.repo / "dry.txt").exists())
        self.assertIn("wt-b2-dry", git_ok(self.repo, "branch", "--list"))

    def test_empty_batch_is_safe_noop(self) -> None:
        """No completed slots: exit 0, no dashboards, master untouched."""
        before = git_ok(self.repo, "rev-parse", "HEAD")
        # Deliberately WITHOUT --skip-dashboards: an empty batch must
        # never reach the dashboard stage on its own.
        state = write_state(self.repo.parent / "empty.json", [])
        proc = run_harvest(self.repo, "--state-file", str(state))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        report = report_of(proc)
        self.assertEqual(report["results"], [])
        self.assertEqual(report["harvested"], [])
        self.assertIsNone(report["dashboards"])
        self.assertEqual(git_ok(self.repo, "rev-parse", "HEAD"), before)
        self.assertIn("nothing to merge", report["summary"])
        pending = write_state(self.repo.parent / "pending.json", [
            {"branch": "wt-b2-pending", "status": "running"}])
        proc = run_harvest(self.repo, "--state-file", str(pending))
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        report = report_of(proc)
        self.assertEqual(report["results"], [
            {"branch": "wt-b2-pending", "status": "skipped",
             "detail": "slot status is running"}])
        self.assertIsNone(report["dashboards"])
        self.assertEqual(git_ok(self.repo, "rev-parse", "HEAD"), before)

    def test_branch_without_new_commits_is_noop(self) -> None:
        """A branch equal to master is a noop and stays intact."""
        git_ok(self.repo, "branch", "wt-b2-even")
        proc = run_harvest(self.repo, "--branch", "wt-b2-even",
                           "--skip-dashboards")
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        report = report_of(proc)
        self.assertEqual(result_by_branch(report, "wt-b2-even")["status"],
                         "noop")
        self.assertIn("wt-b2-even", git_ok(self.repo, "branch", "--list"))


class NegativeHarvestTest(unittest.TestCase):
    """Negative (-) cases: bad inputs fail closed, master stays clean."""

    def setUp(self) -> None:
        self.repo = make_repo()
        self.addCleanup(shutil.rmtree, self.repo.parent, True)

    def test_placeholder_subject_refused(self) -> None:
        """complete slice wt-* subjects are refused; branch left intact."""
        make_branch(self.repo, "wt-b2-place", {"place.txt": "x\n"},
                    "complete slice wt-b2-place: frobnicator")
        before = git_ok(self.repo, "rev-parse", "HEAD")
        proc = run_harvest(self.repo, "--branch", "wt-b2-place",
                           "--skip-dashboards")
        self.assertEqual(proc.returncode, 1, proc.stderr[-2000:])
        report = report_of(proc)
        item = result_by_branch(report, "wt-b2-place")
        self.assertEqual(item["status"], "rejected_commit_msg")
        self.assertEqual(git_ok(self.repo, "rev-parse", "HEAD"), before)
        self.assertFalse((self.repo / "place.txt").exists())
        self.assertIn("wt-b2-place", git_ok(self.repo, "branch", "--list"))

    def test_empty_subject_refused(self) -> None:
        """Empty commit subjects are refused like placeholders."""
        git_ok(self.repo, "checkout", "-b", "wt-b2-empty")
        commit_file(self.repo, "empty.txt", "x\n", "", allow_empty=True)
        git_ok(self.repo, "checkout", "master")
        before = git_ok(self.repo, "rev-parse", "HEAD")
        proc = run_harvest(self.repo, "--branch", "wt-b2-empty",
                           "--skip-dashboards")
        self.assertEqual(proc.returncode, 1, proc.stderr[-2000:])
        report = report_of(proc)
        self.assertEqual(result_by_branch(report, "wt-b2-empty")["status"],
                         "rejected_commit_msg")
        self.assertEqual(git_ok(self.repo, "rev-parse", "HEAD"), before)
        self.assertIn("wt-b2-empty", git_ok(self.repo, "branch", "--list"))

    def test_verify_failure_rolls_back(self) -> None:
        """Non-zero verify resets master; stderr tail is recorded."""
        make_branch(self.repo, "wt-b2-badverify", {"bad.txt": "bad\n"},
                    "feat: bad change")
        pre_sha = git_ok(self.repo, "rev-parse", "HEAD")
        state = write_state(self.repo.parent / "bad.json", [
            {"branch": "wt-b2-badverify", "status": "completed",
             "verify_cmd": FAIL_CMD},
        ])
        proc = run_harvest(self.repo, "--state-file", str(state),
                           "--skip-dashboards")
        self.assertEqual(proc.returncode, 1, proc.stderr[-2000:])
        report = report_of(proc)
        item = result_by_branch(report, "wt-b2-badverify")
        self.assertEqual(item["status"], "verify_failed")
        self.assertEqual(item["pre_sha"], pre_sha)
        self.assertEqual(item["head"], pre_sha)
        self.assertIn("boom-tail-marker", item.get("tail", ""))
        self.assertEqual(git_ok(self.repo, "rev-parse", "HEAD"), pre_sha)
        self.assertFalse((self.repo / "bad.txt").exists())
        self.assertIn("wt-b2-badverify",
                      git_ok(self.repo, "branch", "--list"))

    def test_verify_timeout_rolls_back(self) -> None:
        """A hung verify command is killed and master is restored."""
        make_branch(self.repo, "wt-b2-hung", {"hung.txt": "hung\n"},
                    "feat: hung change")
        pre_sha = git_ok(self.repo, "rev-parse", "HEAD")
        sleep_cmd = [sys.executable, "-c",
                     "import time; time.sleep(60)"]
        state = write_state(self.repo.parent / "hung.json", [
            {"branch": "wt-b2-hung", "status": "completed",
             "verify_cmd": sleep_cmd},
        ])
        proc = run_harvest(self.repo, "--state-file", str(state),
                           "--skip-dashboards", "--verify-timeout-s", "2")
        self.assertEqual(proc.returncode, 1, proc.stderr[-2000:])
        report = report_of(proc)
        item = result_by_branch(report, "wt-b2-hung")
        self.assertEqual(item["status"], "verify_failed")
        self.assertIn("timed out", item.get("detail", ""))
        self.assertEqual(git_ok(self.repo, "rev-parse", "HEAD"), pre_sha)
        self.assertFalse((self.repo / "hung.txt").exists())

    def test_requeue_backlog_written(self) -> None:
        """Failed slots land in the backlog as retained-author fixes."""
        make_branch(self.repo, "wt-b2-req", {"req.txt": "x\n"},
                    "complete slice wt-b2-req: placeholder")
        backlog = self.repo.parent / "backlog.jsonl"
        proc = run_harvest(self.repo, "--branch", "wt-b2-req",
                           "--skip-dashboards",
                           "--requeue-failures", str(backlog))
        self.assertEqual(proc.returncode, 1, proc.stderr[-2000:])
        report = report_of(proc)
        self.assertEqual(report["requeue"], {"written": 1,
                                            "path": str(backlog)})
        lines = backlog.read_text(encoding="utf-8").splitlines()
        self.assertEqual(len(lines), 1)
        record = json.loads(lines[0])
        self.assertEqual(record["kind"], "retained-author-fix")
        self.assertEqual(record["branch"], "wt-b2-req")
        self.assertEqual(record["status"], "rejected_commit_msg")

    def test_invalid_inputs_fail_closed(self) -> None:
        """Missing state, corrupt JSON, and no-input runs exit non-zero."""
        missing = self.repo.parent / "does-not-exist.json"
        proc = run_harvest(self.repo, "--state-file", str(missing),
                           "--skip-dashboards")
        self.assertNotEqual(proc.returncode, 0)
        corrupt = self.repo.parent / "corrupt.json"
        corrupt.write_text("{not json", encoding="utf-8")
        proc = run_harvest(self.repo, "--state-file", str(corrupt),
                           "--skip-dashboards")
        self.assertNotEqual(proc.returncode, 0)
        proc = run_harvest(self.repo, "--skip-dashboards")
        self.assertEqual(proc.returncode, 2)
        proc = run_harvest(self.repo, "--branch", "wt-b2-ghost",
                           "--skip-dashboards")
        self.assertEqual(proc.returncode, 1, proc.stderr[-2000:])
        report = report_of(proc)
        self.assertEqual(result_by_branch(report, "wt-b2-ghost")["status"],
                         "error")


class RegressionHarvestTest(unittest.TestCase):
    """Regression cases: rollback invariants that must never regress."""

    def setUp(self) -> None:
        self.repo = make_repo()
        self.addCleanup(shutil.rmtree, self.repo.parent, True)

    def test_conflict_rollback_preserves_prior_harvests(self) -> None:
        """A later conflict keeps earlier harvests and restores pre_sha."""
        commit_file(self.repo, "shared.txt", "base\n", "base shared file")
        make_branch(self.repo, "wt-b2-first", {"shared.txt": "first\n"},
                    "feat: first change")
        make_branch(self.repo, "wt-b2-second", {"shared.txt": "second\n"},
                    "feat: second change")
        before_second = git_ok(self.repo, "rev-parse", "HEAD")
        second_sha = git_ok(self.repo, "rev-parse", "wt-b2-second")
        state = write_state(self.repo.parent / "conflict.json", [
            {"branch": "wt-b2-first", "status": "completed"},
            {"branch": "wt-b2-second", "status": "completed"},
        ])
        proc = run_harvest(self.repo, "--state-file", str(state),
                           "--skip-dashboards")
        self.assertEqual(proc.returncode, 1, proc.stderr[-2000:])
        report = report_of(proc)
        first = result_by_branch(report, "wt-b2-first")
        second = result_by_branch(report, "wt-b2-second")
        self.assertEqual(first["status"], "harvested")
        self.assertEqual(second["status"], "conflict")
        self.assertIn("shared.txt", second.get("files", []))
        # The clean harvest survives; master holds exactly its content.
        self.assertEqual((self.repo / "shared.txt").read_text(), "first\n")
        head = git_ok(self.repo, "rev-parse", "HEAD")
        self.assertEqual(head, second.get("head"))
        self.assertNotEqual(head, before_second)
        # The conflicting branch is untouched for its retained author.
        self.assertEqual(git_ok(self.repo, "rev-parse", "wt-b2-second"),
                         second_sha)
        self.assertNotIn("wt-b2-first", git_ok(self.repo, "branch", "--list"))
        self.assertIn("wt-b2-second", git_ok(self.repo, "branch", "--list"))

    def test_verify_failure_restores_exact_bytes(self) -> None:
        """Rollback restores the exact pre_sha tree, byte for byte."""
        commit_file(self.repo, "keep.txt", "keep-me\n", "base keep file")
        commit_file(self.repo, "other.txt", "other\n", "base other file")
        pre_sha = git_ok(self.repo, "rev-parse", "HEAD")
        make_branch(self.repo, "wt-b2-clobber",
                    {"keep.txt": "CLOBBERED\n", "new.txt": "new\n"},
                    "feat: clobber keep")
        state = write_state(self.repo.parent / "clobber.json", [
            {"branch": "wt-b2-clobber", "status": "completed",
             "verify_cmd": FAIL_CMD},
        ])
        proc = run_harvest(self.repo, "--state-file", str(state),
                           "--skip-dashboards")
        self.assertEqual(proc.returncode, 1, proc.stderr[-2000:])
        self.assertEqual(git_ok(self.repo, "rev-parse", "HEAD"), pre_sha)
        self.assertEqual((self.repo / "keep.txt").read_text(), "keep-me\n")
        self.assertEqual((self.repo / "other.txt").read_text(), "other\n")
        self.assertFalse((self.repo / "new.txt").exists())
        status = git_ok(self.repo, "status", "--porcelain=v1")
        self.assertEqual(status, "")


class FakeRemote:
    """Hermetic remote seams: scripted run_fn + queue_state_fn, zero SSH.

    ``run_fn`` records every call and simulates git-bundle/rsync/enqueue
    outcomes; ``enqueue`` calls additionally append job rows into
    ``live_queue`` so a later tick can observe them as queued.
    """

    def __init__(self, bundle_code: int = 0,
                 rsync_fail_hosts: tuple[str, ...] = (),
                 enqueue_code: int = 0) -> None:
        self.bundle_code = bundle_code
        self.rsync_fail_hosts = set(rsync_fail_hosts)
        self.enqueue_code = enqueue_code
        self.calls: list[tuple[str, list[str]]] = []
        self.live_queue: list[dict] = []
        self.cell: dict[str, str] = {}

    def run_fn(self, argv: list[str], cwd: object,
               timeout: float) -> tuple:
        if argv[:3] == ["git", "bundle", "create"]:
            self.calls.append(("bundle", list(argv)))
            self.cell["bundle"] = argv[3]
            if self.bundle_code != 0:
                return (self.bundle_code, "", "bundle-boom", False)
            return (0, "", "", False)
        if any("remote_ssh" in str(part) for part in argv):
            self.calls.append(("rsync", list(argv)))
            host = str(argv[-1]).split(":", 1)[0]
            if host in self.rsync_fail_hosts:
                return (1, "", "rsync-boom " + host, False)
            return (0, "", "", False)
        if "enqueue" in argv:
            self.calls.append(("enqueue", list(argv)))
            label = argv[argv.index("--label") + 1]
            cmd = argv[argv.index("--cmd") + 1]
            if self.enqueue_code != 0:
                return (self.enqueue_code, "", "enqueue-boom", False)
            self.live_queue.append({"label": label, "cmd": cmd,
                                    "status": "queued"})
            return (0, '{"ok": true}', "", False)
        raise AssertionError("unexpected remote call: " + " ".join(argv))

    def queue_state_fn(self) -> dict:
        """Serve the jobs enqueued so far as the queued band."""
        return {"queued": list(self.live_queue), "running": []}

    def kinds(self, kind: str) -> list[list[str]]:
        """Argv lists recorded for one call kind."""
        return [argv for name, argv in self.calls if name == kind]


class AutoEnqueueRemoteTest(unittest.TestCase):
    """INV-QUAL-007 triad for --auto-enqueue-remote (hermetic, zero SSH)."""

    def setUp(self) -> None:
        self.repo = make_repo()
        self.addCleanup(shutil.rmtree, self.repo.parent, True)
        if str(ROOT / "scripts") not in sys.path:
            sys.path.insert(0, str(ROOT / "scripts"))
        import fleet_harvest as fh
        self.fh = fh

    def _run_main(self, *extra: str, remote: FakeRemote,
                  presets: str | None = None) -> tuple[int, dict]:
        """Run main() with injected seams; capture the stdout JSON report."""
        import contextlib
        import io
        argv = ["--repo", str(self.repo), "--skip-dashboards",
                "--auto-enqueue-remote"] + list(extra)
        if presets is not None:
            argv += ["--remote-presets", presets]
        buf = io.StringIO()
        with contextlib.redirect_stdout(buf):
            rc = self.fh.main(argv, run_fn=remote.run_fn,
                              queue_state_fn=remote.queue_state_fn)
        return rc, json.loads(buf.getvalue())

    def _sha(self) -> str:
        return git_ok(self.repo, "rev-parse", "--short=9", "HEAD")

    # -- positive (+) ----------------------------------------------------

    def test_enqueues_deduplicated_jobs_after_landing_commits(self) -> None:
        """Landed commits => bundle + 3 rsyncs + 4 mac-pool enqueues."""
        make_branch(self.repo, "wt-auto-one", {"auto.txt": "auto\n"},
                    "feat: auto enqueue slice")
        remote = FakeRemote()
        rc, report = self._run_main("--branch", "wt-auto-one", remote=remote)
        self.assertEqual(rc, 0, json.dumps(report.get("results")))
        sha = self._sha()
        enq = report["remote_enqueue"]
        self.assertTrue(enq["bundle_ok"])
        self.assertEqual(enq["bundle"],
                         "/tmp/jvm-master-sync-" + sha + ".bundle")
        bundles = remote.kinds("bundle")
        self.assertEqual(len(bundles), 1)
        self.assertIn("refs/heads/master", bundles[0])
        rsyncs = remote.kinds("rsync")
        self.assertEqual(len(rsyncs), 3)
        for host in ("aarch64-darwin-3.lan", "aarch64-darwin-4.lan",
                     "aarch64-darwin-5.lan"):
            self.assertTrue(any(host in arg for argv in rsyncs
                                for arg in argv), host)
        enqueues = remote.kinds("enqueue")
        self.assertEqual(len(enqueues), 4)
        labels = sorted(argv[argv.index("--label") + 1]
                        for argv in enqueues)
        self.assertEqual(labels, sorted([
            "d5-p0-verify-" + sha, "pixel-graal-normal-" + sha,
            "pixel-temurin-normal-" + sha, "pixel-temurin-opt-" + sha]))
        for argv in enqueues:
            self.assertIn("mac-pool",
                          argv[argv.index("--host") + 1:])
            cmd = argv[argv.index("--cmd") + 1]
            self.assertIn(sha, cmd)
        pixel_cmds = [argv[argv.index("--cmd") + 1] for argv in enqueues
                      if "pixel-" in argv[argv.index("--label") + 1]]
        self.assertEqual(len(pixel_cmds), 3)
        for cmd in pixel_cmds:
            self.assertIn("scripts/pixel_remote_bootstrap.sh", cmd)
            self.assertIn("--repo-sync-bundle /tmp/jvm-master-sync-" +
                          sha + ".bundle", cmd)
        self.assertEqual((self.repo / "auto.txt").read_text(), "auto\n")
        self.assertIn("Remote enqueue: 4 enqueued", report["summary"])

    def test_skips_when_zero_commits_landed(self) -> None:
        """A noop batch never touches the remote seams."""
        git_ok(self.repo, "branch", "wt-auto-even")
        remote = FakeRemote()
        rc, report = self._run_main("--branch", "wt-auto-even", remote=remote)
        self.assertEqual(rc, 0)
        self.assertEqual(remote.calls, [])
        self.assertIsNone(report["remote_enqueue"])

    def test_dry_run_never_touches_remote(self) -> None:
        """Dry-run reports would_harvest but schedules nothing."""
        make_branch(self.repo, "wt-auto-dry", {"dry.txt": "dry\n"},
                    "feat: dry slice")
        remote = FakeRemote()
        rc, report = self._run_main("--branch", "wt-auto-dry", "--dry-run",
                                    remote=remote)
        self.assertEqual(rc, 0)
        self.assertEqual(remote.calls, [])
        self.assertIsNone(report["remote_enqueue"])

    def test_skips_duplicates_already_queued(self) -> None:
        """Presets already covering HEAD are skipped, the rest enqueue."""
        make_branch(self.repo, "wt-auto-dup", {"dup.txt": "dup\n"},
                    "feat: dup slice")
        remote = FakeRemote()

        def seeded_queue() -> dict:
            bundle = remote.cell.get("bundle", "")
            sha = bundle.split("jvm-master-sync-")[-1].removesuffix(
                ".bundle") if bundle else ""
            return {
                "queued": [
                    {"label": "d5-p0-verify-" + sha,
                     "cmd": "git fetch /tmp/jvm-master-sync-" + sha +
                            ".bundle verify"},
                    {"label": "pixel-temurin-opt-" + sha,
                     "cmd": "bash scripts/pixel_remote_bootstrap.sh "
                            "--variant temurin-jar --way opt pixel-temurin-opt"},
                ],
                "running": [],
            }

        import contextlib
        import io
        buf = io.StringIO()
        with contextlib.redirect_stdout(buf):
            rc = self.fh.main(
                ["--repo", str(self.repo), "--skip-dashboards",
                 "--branch", "wt-auto-dup", "--auto-enqueue-remote"],
                run_fn=remote.run_fn, queue_state_fn=seeded_queue)
        self.assertEqual(rc, 0)
        report = json.loads(buf.getvalue())
        enq = report["remote_enqueue"]
        self.assertEqual(sorted(enq["skipped_existing"]), sorted(
            ["d5-p0-verify-" + self._sha(),
             "pixel-temurin-opt-" + self._sha()]))
        self.assertEqual(sorted(enq["enqueued"]), sorted(
            ["pixel-graal-normal-" + self._sha(),
             "pixel-temurin-normal-" + self._sha()]))

    # -- negative (-) ----------------------------------------------------

    def test_bundle_failure_warns_without_rollback(self) -> None:
        """Bundle errors fail closed: warning only, commits stay landed."""
        make_branch(self.repo, "wt-auto-bun", {"bun.txt": "bun\n"},
                    "feat: bundle fail slice")
        remote = FakeRemote(bundle_code=128)
        rc, report = self._run_main("--branch", "wt-auto-bun", remote=remote)
        self.assertEqual(rc, 0)
        enq = report["remote_enqueue"]
        self.assertFalse(enq["bundle_ok"])
        self.assertEqual(enq["enqueued"], [])
        self.assertTrue(any("bundle" in w for w in enq["warnings"]))
        self.assertEqual(remote.kinds("rsync"), [])
        self.assertEqual(remote.kinds("enqueue"), [])
        # Landed commits are NOT rolled back by a scheduling failure.
        self.assertEqual((self.repo / "bun.txt").read_text(), "bun\n")
        self.assertNotIn("wt-auto-bun",
                         git_ok(self.repo, "branch", "--list"))

    def test_rsync_partial_failure_continues(self) -> None:
        """One unreachable host warns; the other two still schedule."""
        make_branch(self.repo, "wt-auto-part", {"part.txt": "part\n"},
                    "feat: partial rsync slice")
        remote = FakeRemote(rsync_fail_hosts=("aarch64-darwin-4.lan",))
        rc, report = self._run_main("--branch", "wt-auto-part", remote=remote)
        self.assertEqual(rc, 0)
        enq = report["remote_enqueue"]
        self.assertTrue(enq["bundle_ok"])
        self.assertEqual(len(remote.kinds("rsync")), 3)
        self.assertFalse(enq["rsync"]["aarch64-darwin-4.lan"])
        self.assertTrue(enq["rsync"]["aarch64-darwin-3.lan"])
        self.assertTrue(any("aarch64-darwin-4.lan" in w
                            for w in enq["warnings"]))
        self.assertEqual(len(enq["enqueued"]), 4)
        self.assertEqual((self.repo / "part.txt").read_text(), "part\n")

    def test_rsync_total_failure_skips_enqueue(self) -> None:
        """No host reachable => warn, enqueue nothing, keep commits."""
        make_branch(self.repo, "wt-auto-all", {"all.txt": "all\n"},
                    "feat: total rsync fail slice")
        remote = FakeRemote(rsync_fail_hosts=(
            "aarch64-darwin-3.lan", "aarch64-darwin-4.lan",
            "aarch64-darwin-5.lan"))
        rc, report = self._run_main("--branch", "wt-auto-all", remote=remote)
        self.assertEqual(rc, 0)
        enq = report["remote_enqueue"]
        self.assertEqual(enq["enqueued"], [])
        self.assertEqual(remote.kinds("enqueue"), [])
        self.assertTrue(any("no remote host" in w for w in enq["warnings"]))
        self.assertEqual((self.repo / "all.txt").read_text(), "all\n")

    def test_unknown_preset_skipped_others_enqueued(self) -> None:
        """An unknown preset warns and skips; valid presets still land."""
        make_branch(self.repo, "wt-auto-mix", {"mix.txt": "mix\n"},
                    "feat: mixed presets slice")
        remote = FakeRemote()
        rc, report = self._run_main("--branch", "wt-auto-mix", remote=remote,
                                    presets="verify,bogus-preset")
        self.assertEqual(rc, 0)
        enq = report["remote_enqueue"]
        self.assertEqual(enq["enqueued"],
                         ["d5-p0-verify-" + self._sha()])
        self.assertEqual(enq["skipped"], ["bogus-preset"])
        self.assertTrue(any("bogus-preset" in w for w in enq["warnings"]))

    # -- regression ------------------------------------------------------

    def test_enqueue_failure_warns_without_rollback(self) -> None:
        """Queue rejections never roll back landed commits (rc stays 0)."""
        make_branch(self.repo, "wt-auto-qfail", {"qf.txt": "qf\n"},
                    "feat: queue fail slice")
        remote = FakeRemote(enqueue_code=1)
        rc, report = self._run_main("--branch", "wt-auto-qfail", remote=remote)
        self.assertEqual(rc, 0)
        enq = report["remote_enqueue"]
        self.assertEqual(enq["enqueued"], [])
        self.assertEqual(len(enq["warnings"]), 4)
        self.assertEqual((self.repo / "qf.txt").read_text(), "qf\n")

    def test_preset_job_shapes(self) -> None:
        """Exact label/cmd contract per preset; unknown presets raise."""
        label, cmd = self.fh.build_preset_job("verify", "abc123def")
        self.assertEqual(label, "d5-p0-verify-abc123def")
        self.assertIn("/tmp/jvm-master-sync-abc123def.bundle", cmd)
        label, cmd = self.fh.build_preset_job("pixel-temurin-opt",
                                              "abc123def")
        self.assertEqual(label, "pixel-temurin-opt-abc123def")
        self.assertIn("--variant temurin-jar", cmd)
        self.assertIn("--way opt", cmd)
        self.assertIn("--repo-sync-bundle "
                      "/tmp/jvm-master-sync-abc123def.bundle", cmd)
        label, cmd = self.fh.build_preset_job("pixel-graal-normal",
                                              "abc123def")
        self.assertIn("--variant graal-jar", cmd)
        self.assertIn("--way normal", cmd)
        with self.assertRaises(ValueError):
            self.fh.build_preset_job("bogus-preset", "abc123def")
        with self.assertRaises(ValueError):
            self.fh.build_preset_job("pixel-unknownway-opt", "abc123def")

    def test_running_band_match_counts_as_duplicate(self) -> None:
        """A running job covering preset@HEAD blocks a second enqueue."""
        state = {"queued": [],
                 "running": [{"label": "job-1",
                              "cmd": "fetch /tmp/jvm-master-sync-abc123def.bundle "
                                     "pixel-temurin-normal run"}]}
        self.assertTrue(self.fh.preset_already_queued(
            state, "pixel-temurin-normal",
            "pixel-temurin-normal-abc123def", "abc123def"))
        self.assertFalse(self.fh.preset_already_queued(
            state, "verify", "d5-p0-verify-abc123def", "abc123def"))


if __name__ == "__main__":
    unittest.main()
