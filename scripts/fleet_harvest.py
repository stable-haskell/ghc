#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Deterministic automated wave harvester (Slice B2).

Batch-harvests completed fleet-worker branches onto ``master`` with a
fail-closed pipeline per branch:

1. **Commit Message Gate** — refuses placeholder subjects (``complete
   slice wt-`` or empty subjects) and leaves the branch intact for a
   retained-author fix.
2. **Clean Cherry-Pick** — records ``pre_sha`` and applies the branch
   commits onto ``master`` via ``git cherry-pick``. On conflict the pick
   is aborted, ``master`` is restored to ``pre_sha``, and the conflicting
   file list is recorded.
3. **Bounded Verification Gate** — runs the slot's declared
   ``verify_cmd`` under an explicit timeout. On non-zero exit or timeout
   ``master`` is reset cleanly to ``pre_sha`` and the tail of stderr is
   recorded.
4. **Success** — marks the branch ``harvested``, removes its worktree,
   deletes the merged branch, and prunes worktree metadata.

Once per batch (not per branch), when at least one branch harvested
cleanly: runs ``sync_todo_tracks.py --sync``,
``refresh_all_dashboards.py`` and ``check_all_dashboards.py`` a single
time and commits the dashboard refresh if dirty. Optionally refreshes a
golden APFS CoW build template and requeues failed slots as
retained-author fix tasks.

State file schema (``fleet_wave_runner.py`` state)::

    {"slots": [{"branch": "wt-b2-foo", "status": "completed",
                "verify_cmd": ["./check.sh"], "worktree": "/path/x"}]}

A bare JSON list of slot objects is also accepted. Only slots whose
``status`` is ``completed`` (``complete``/``done``/``success`` aliases)
are harvested; anything else is reported ``skipped``. ``verify_cmd``
may be a list (preferred) or a shell-split string; absent means no
verification step. Alternatively pass ``--branch`` (repeatable) instead
of ``--state-file``; such slots have no verify command.

Stdlib only. Every subprocess call carries an explicit timeout. Output
is pure JSON on stdout (including a one-paragraph ``summary``); human
progress goes to stderr and the paragraph is duplicated there.

Exit codes: 0 = the run completed (per-branch failures are data inside
the JSON report); 1 = harvester/dashboard infrastructure failure or at
least one slot needs retained-author attention; 2 = usage error.
"""

from __future__ import annotations

import argparse
import json
import os
import shlex
import shutil
import subprocess
import sys
import time
from pathlib import Path

try:
    from scripts import remote_preflight as _preflight
except ImportError:  # direct-script execution: scripts/ is sys.path[0]
    try:
        import remote_preflight as _preflight  # type: ignore[no-redef]
    except ImportError:
        _preflight = None  # type: ignore[assignment]

REPO = Path(__file__).resolve().parents[1]

COMPLETED_STATUSES = frozenset({"completed", "complete", "done", "success"})
# Note [Commit message gate]: placeholder worker subjects always contain
# this needle (case-insensitive); anything containing it is refused and
# left for the retained author (See harvest_branch).
PLACEHOLDER_NEEDLE = "complete slice wt-"

GIT_TIMEOUT_S = 120
DASHBOARD_TIMEOUT_S = 1200
GATE_TIMEOUT_S = 300
TAIL_LINES = 20

# Note [Zero-agent remote scheduling]: when --auto-enqueue-remote is set and
# the batch landed >= 1 new commit on master, main() bundles master, rsyncs
# the bundle to the mac pool, and enqueues the missing --remote-presets via
# remote_queue.py onto --host mac-pool. Dedup is per preset@HEAD so a HEAD is
# never enqueued twice. Every remote step warns cleanly and never rolls back
# landed commits (See auto_enqueue_remote).
REMOTE_SYNC_HOSTS = (
    "aarch64-darwin-3.lan",
    "aarch64-darwin-4.lan",
    "aarch64-darwin-5.lan",
)
REMOTE_BUNDLE_TIMEOUT_S = 120
REMOTE_RSYNC_TIMEOUT_S = 300
REMOTE_QUEUE_TIMEOUT_S = 60
DEFAULT_REMOTE_PRESETS = ("verify,pixel-temurin-opt,pixel-graal-normal,"
                          "pixel-temurin-normal")
# Short preset variant names map to pixel.sh --variant values.
PIXEL_VARIANT_BY_SHORT = {
    "temurin": "temurin-jar",
    "graal": "graal-jar",
    "stock": "stock",
    "stock-stable-ghc": "stock-stable-ghc",
    "ghc-ng-ncg": "ghc-ng-ncg",
    "ghc-ng-llvm": "ghc-ng-llvm",
}

DASHBOARD_STEPS = (
    ["scripts/sync_todo_tracks.py", "--sync"],
    ["scripts/refresh_all_dashboards.py"],
    ["scripts/check_all_dashboards.py"],
)


def log(message: str) -> None:
    """Human progress goes to stderr; stdout stays pure JSON."""
    print("fleet_harvest: " + message, file=sys.stderr)


def run_cmd(argv: list[str], cwd: Path,
            timeout: float) -> tuple[int | None, str, str, bool]:
    """Run argv; return (code, stdout, stderr, timed_out).

    ``code`` is ``None`` when the call timed out. Never raises on
    process failure; only on argv/cwd programming errors.
    """
    try:
        proc = subprocess.run(
            argv, cwd=str(cwd), capture_output=True, text=True,
            timeout=timeout)
    except subprocess.TimeoutExpired as exc:
        out = exc.stdout if isinstance(exc.stdout, str) else ""
        err = exc.stderr if isinstance(exc.stderr, str) else ""
        return None, out or "", err or "", True
    except OSError as exc:
        return 127, "", "failed to execute: " + str(exc), False
    return proc.returncode, proc.stdout, proc.stderr, False


def git(repo: Path, *args: str,
        timeout: float = GIT_TIMEOUT_S) -> tuple[int, str, str]:
    """Run a git command; return (code, stdout stripped, stderr stripped)."""
    code, out, err, timed_out = run_cmd(["git"] + list(args), repo, timeout)
    if timed_out:
        return 124, "", "git timed out: " + " ".join(args)
    code_int = code if code is not None else 124
    return code_int, out.strip(), err.strip()


def tail_lines(text: str, limit: int = TAIL_LINES) -> str:
    """Last ``limit`` lines of text (no backslash-in-fstring tricks)."""
    lines = text.strip().splitlines()
    return "\n".join(lines[-limit:])


def load_slots(state_file: Path) -> list[dict]:
    """Load harvest slots; fail closed on unreadable/corrupt input."""
    try:
        raw = state_file.read_text(encoding="utf-8")
    except OSError as exc:
        raise ValueError("cannot read state file: " + str(exc)) from exc
    try:
        data = json.loads(raw)
    except ValueError as exc:
        raise ValueError("corrupt state JSON: " + str(exc)) from exc
    if isinstance(data, dict):
        slots = data.get("slots", data.get("branches", []))
    elif isinstance(data, list):
        slots = data
    else:
        raise ValueError("state must be an object with 'slots' or a list")
    if not isinstance(slots, list):
        raise ValueError("state 'slots' must be a list")
    out: list[dict] = []
    for entry in slots:
        if isinstance(entry, str):
            out.append({"branch": entry})
        elif isinstance(entry, dict):
            out.append(dict(entry))
        else:
            raise ValueError("each slot must be an object or branch string")
    return out


def normalize_verify_cmd(raw: object) -> list[str] | None:
    """Normalize a slot's verify_cmd; raise ValueError when malformed."""
    if raw is None:
        return None
    if isinstance(raw, str):
        parts = shlex.split(raw)
        if not parts:
            raise ValueError("verify_cmd string splits to nothing")
        return parts
    if isinstance(raw, list):
        if not raw or not all(isinstance(p, str) for p in raw):
            raise ValueError("verify_cmd list must be non-empty strings")
        return list(raw)
    raise ValueError("verify_cmd must be a list of strings or a string")


def branch_exists(repo: Path, branch: str) -> bool:
    """True when refs/heads/<branch> resolves; fail closed on odd names."""
    if not branch or branch.startswith("-") or ".." in branch:
        return False
    code, _, _ = git(repo, "rev-parse", "--verify", "--quiet",
                     "refs/heads/" + branch)
    return code == 0


def commits_ahead(repo: Path, branch: str) -> tuple[int, list[str]]:
    """Return (count, subjects oldest-first) of commits ahead of master."""
    code, out, _ = git(repo, "rev-list", "--count", "master.." + branch)
    if code != 0:
        return -1, []
    try:
        count = int(out.strip())
    except ValueError:
        return -1, []
    if count == 0:
        return 0, []
    code, out, _ = git(repo, "log", "--reverse", "--format=%s",
                       "master.." + branch)
    if code != 0:
        return -1, []
    subjects = out.splitlines()
    # Note [Empty subjects survive]: the git helper strips output, so a
    # single empty subject collapses to zero lines. Any shortfall versus
    # the authoritative rev-list count is an unverifiable subject, which
    # the gate must refuse, so pad fail-closed with empty strings.
    if len(subjects) < count:
        subjects += [""] * (count - len(subjects))
    return count, subjects


def is_placeholder_subject(subject: str) -> bool:
    """Placeholder gate: empty subjects or the worker placeholder needle."""
    if not subject.strip():
        return True
    return PLACEHOLDER_NEEDLE in subject.lower()


def ensure_clean_master(repo: Path) -> tuple[bool, str]:
    """Checkout master and refuse dirty trees; fail closed before mutating."""
    code, head, _ = git(repo, "rev-parse", "--abbrev-ref", "HEAD")
    if code != 0:
        return False, "cannot determine HEAD"
    if head != "master":
        code, _, err = git(repo, "checkout", "master")
        if code != 0:
            return False, "cannot checkout master: " + tail_lines(err, 5)
    code, status, _ = git(
        repo, "status", "--porcelain=v1", "--untracked-files=no",
        "--", ":(exclude)docs/reports/",
    )
    if code != 0:
        return False, "cannot inspect working tree"
    if status.strip():
        return False, "working tree dirty; refusing to harvest"
    git(repo, "checkout", "--", "docs/reports/")
    return True, ""


def worktree_paths_for_branch(repo: Path, branch: str) -> list[str]:
    """Absolute worktree paths currently hosting ``branch``."""
    code, out, _ = git(repo, "worktree", "list", "--porcelain")
    if code != 0:
        return []
    paths: list[str] = []
    current: str | None = None
    for line in out.splitlines():
        if line.startswith("worktree "):
            current = line[len("worktree "):].strip()
        elif line.strip() == "":
            current = None
        elif line.startswith("branch refs/heads/"):
            name = line[len("branch refs/heads/"):].strip()
            if name == branch and current:
                paths.append(current)
    return paths


def cleanup_branch(repo: Path, branch: str) -> dict:
    """Remove linked worktrees, delete the branch, prune; record warnings."""
    warnings: list[str] = []
    removed: list[str] = []
    for path in worktree_paths_for_branch(repo, branch):
        if "/.build/fleet/pool/" in path.replace("\\", "/"):
            # Pool slots are persistent; detach onto master instead of deleting.
            git(repo, "-C", path, "checkout", "--detach", "master")
            continue
        code, _, err = git(repo, "worktree", "remove", "--force", path)
        if code != 0:
            warnings.append("worktree remove " + path + ": " + err)
        else:
            removed.append(path)
    code, _, err = git(repo, "branch", "-D", branch)
    if code != 0:
        warnings.append("branch -D " + branch + ": " + tail_lines(err, 5))
    code, _, err = git(repo, "worktree", "prune")
    if code != 0:
        warnings.append("worktree prune: " + tail_lines(err, 5))
    return {"removed_worktrees": removed, "branch_deleted": code == 0 or
            not branch_exists(repo, branch), "warnings": warnings}


def head_sha(repo: Path) -> str:
    """Current HEAD sha, or empty string when unreadable."""
    code, out, _ = git(repo, "rev-parse", "HEAD")
    return out.strip() if code == 0 else ""


# Note [Layer 3 pre-land gate + INV-COMP-008 epoch (Speed S4)]: before a slot
# lands, --preland-gate trial-applies the branch onto master with
# ``git cherry-pick --no-commit``, runs the diff-scoped fast checks from
# scripts/remote_preflight.py (py_compile / bash -n / the two fast compiler
# make targets + the fast CompilerAbiCheck legs) against the trial tree,
# then restores master byte-identical (reset --hard to pre_sha, sequencer
# quit, scoped clean of trial-added files). Trial-applying is required:
# running the checks in the unmodified master tree could neither see
# branch-new files (false preland_gate_failed) nor test branch edits
# (theater for compiler changes). A gate failure leaves the branch intact
# for the retained author (status preland_gate_failed) and master
# untouched. After the batch, whenever the landed files touch
# compiler/RTS/CAS/ghcd/driver/bootstrap paths, invalidate_golden_epoch
# removes the stale .build/fleet/golden-build snapshot and stamps the new
# epoch so workers never inherit stale artifacts (warm_clone_build falls
# back to a cold start when the snapshot is absent).


def slot_changed_files(repo: Path, branch: str,
                       base: str = "HEAD") -> list[str]:
    """Files the branch changes relative to *base*; [] fail-closed."""
    if not branch or branch.startswith("-") or ".." in str(branch):
        return []
    code, out, _ = git(repo, "diff", "--name-only", str(base) + "..." + branch)
    if code != 0:
        return []
    return [line for line in out.splitlines() if line.strip()]


def landed_files_since(repo: Path, base_sha: str) -> list[str]:
    """Files changed on master since *base_sha*; [] fail-closed."""
    if not base_sha:
        return []
    code, out, _ = git(repo, "diff", "--name-only", base_sha, "HEAD")
    if code != 0:
        return []
    return [line for line in out.splitlines() if line.strip()]


def run_preland_gate(repo: Path, branch: str, changed_files: list[str],
                     timeout: float = GATE_TIMEOUT_S) -> dict:
    """Trial-apply *branch*, run the diff-scoped checks, restore master.

    Returns ``{"passed": bool, "checks": [...], "failures": [...]}`` where
    each failure carries ``check``/``rc``/``detail``. Master is restored
    byte-identical however the gate ends; a failed restore itself fails the
    gate. Never raises.
    """
    if _preflight is None:
        return {"passed": False, "checks": [],
                "failures": [{"check": "<preflight unavailable>", "rc": 127,
                              "detail": "remote_preflight module missing"}]}
    try:
        checks = _preflight.select_preland_checks(changed_files)
    except Exception as exc:
        return {"passed": False, "checks": [],
                "failures": [{"check": "<select checks>", "rc": 127,
                              "detail": str(exc)[:300]}]}
    if not checks:
        return {"passed": True, "checks": [], "failures": []}
    pre_sha = head_sha(repo)
    if not pre_sha:
        return {"passed": False, "checks": checks,
                "failures": [{"check": "<read HEAD>", "rc": 127,
                              "detail": "cannot read master HEAD"}]}
    trial_code, _, trial_err = git(repo, "cherry-pick", "--no-commit",
                                   branch)
    if trial_code != 0:
        git(repo, "cherry-pick", "--quit")
        git(repo, "reset", "--hard", pre_sha)
        return {"passed": False, "checks": checks,
                "failures": [{"check": "<trial apply " + branch + ">",
                              "rc": trial_code,
                              "detail": "branch does not apply cleanly: "
                              + tail_lines(trial_err, 5)[:500]}]}
    failures: list[dict] = []
    for check in checks:
        code, out, err, timed_out = run_cmd(["bash", "-lc", check], repo,
                                            timeout)
        if timed_out:
            failures.append({"check": check, "rc": None,
                             "detail": "timed out after "
                             + str(timeout) + "s"})
        elif code != 0:
            failures.append({"check": check, "rc": code,
                             "detail": tail_lines(err or out or "",
                                                  10)[:2000]})
    git(repo, "cherry-pick", "--quit")
    reset_code, _, _ = git(repo, "reset", "--hard", pre_sha)
    # Scoped residue sweep: trial-added files plus check-generated
    # __pycache__ (py_compile always writes). Tracked paths in the list
    # are skipped by clean automatically; the return code is ignored.
    residue = list(changed_files)
    for entry in changed_files:
        if entry.endswith(".py"):
            parent = entry.rpartition("/")[0]
            residue.append((parent + "/" if parent else "")
                           + "__pycache__")
    if residue:
        git(repo, "clean", "-fdq", "--", *residue)
    if reset_code != 0:
        failures.append({"check": "<restore master>", "rc": reset_code,
                         "detail": "trial restore failed; master may be "
                         "dirty at " + pre_sha})
    else:
        diff_code, _, _ = git(repo, "diff", "--quiet")
        staged_code, _, _ = git(repo, "diff", "--cached", "--quiet")
        if diff_code != 0 or staged_code != 0:
            failures.append({"check": "<restore master>", "rc": 1,
                             "detail": "tracked tree not clean after "
                             "trial restore"})
    return {"passed": not failures, "checks": checks, "failures": failures}


def invalidate_golden_epoch(repo: Path,
                            changed_files: list[str] | None = None,
                            epoch_sha: str | None = None) -> dict:
    """INV-COMP-008: drop the stale golden snapshot, stamp the new epoch.

    Removes ``.build/fleet/golden-build`` (the stale marker snapshot) and
    writes ``.build/fleet/golden-build/.epoch.json`` with the current HEAD
    sha. When *changed_files* is given and touches nothing epoch-relevant,
    the snapshot is left alone. Never raises.
    """
    repo = Path(repo)
    golden = repo / ".build" / "fleet" / "golden-build"
    epoch_file = golden / ".epoch.json"
    sha = epoch_sha or head_sha(repo)
    if _preflight is not None and changed_files is not None \
            and not _preflight.needs_epoch_invalidation(changed_files):
        return {"invalidated": False, "epoch": sha,
                "detail": "no epoch-relevant changes; snapshot kept",
                "path": str(epoch_file)}
    try:
        if golden.is_dir() and not golden.is_symlink():
            shutil.rmtree(golden)
        elif golden.is_symlink() or golden.is_file():
            golden.unlink()
        golden.mkdir(parents=True, exist_ok=True)
        epoch_file.write_text(json.dumps(
            {"epoch": sha, "invalidated_at": time.time(),
             "tool": "fleet_harvest",
             "reason": "INV-COMP-008: compiler/RTS/CAS/ghcd/driver/"
             "bootstrap sources changed"},
            sort_keys=True, indent=2) + "\n", encoding="utf-8")
    except OSError as exc:
        return {"invalidated": False, "epoch": sha,
                "detail": "epoch stamp failed: " + str(exc),
                "path": str(epoch_file)}
    return {"invalidated": True, "epoch": sha,
            "detail": "stale golden-build removed; epoch stamped",
            "path": str(epoch_file)}


def harvest_branch(repo: Path, branch: str,
                   verify_cmd: list[str] | None,
                   verify_timeout_s: float) -> dict:
    """Run the gated pipeline for one branch; never raises on git failure."""
    result: dict = {"branch": branch, "verify_cmd": verify_cmd}
    if not branch_exists(repo, branch):
        result["status"] = "error"
        result["detail"] = "branch does not exist"
        return result
    count, subjects = commits_ahead(repo, branch)
    if count < 0:
        result["status"] = "error"
        result["detail"] = "cannot list commits ahead of master"
        return result
    result["commits"] = count
    if count == 0:
        result["status"] = "noop"
        result["detail"] = "no commits ahead of master"
        return result
    # Note [Commit message gate]: placeholder subjects are refused before
    # any mutation so the retained author can fix the branch in place.
    bad = [s for s in subjects if is_placeholder_subject(s)]
    if bad:
        result["status"] = "rejected_commit_msg"
        result["detail"] = "placeholder commit subject refused"
        result["subjects"] = bad
        return result
    pre_sha = head_sha(repo)
    if not pre_sha:
        result["status"] = "error"
        result["detail"] = "cannot read pre-harvest HEAD"
        return result
    result["pre_sha"] = pre_sha
    code, out, _ = git(repo, "rev-list", "--reverse", "master.." + branch)
    shas = [s for s in out.splitlines() if s.strip()]
    if code != 0 or not shas:
        result["status"] = "error"
        result["detail"] = "cannot enumerate branch commits"
        return result
    code, _, err = git(repo, "cherry-pick", *shas)
    if code != 0:
        # Capture the unmerged file list BEFORE aborting the pick.
        _, unmerged, _ = git(repo, "diff", "--name-only",
                             "--diff-filter=U")
        git(repo, "cherry-pick", "--abort")
        git(repo, "reset", "--hard", pre_sha)
        result["status"] = "conflict"
        result["detail"] = "cherry-pick conflict; master restored"
        files = [f for f in unmerged.splitlines() if f.strip()]
        result["files"] = sorted(files)
        result["head"] = head_sha(repo)
        return result
    if verify_cmd:
        vcode, vout, verr, vtimeout = run_cmd(
            verify_cmd, repo, verify_timeout_s)
        if vtimeout or vcode != 0:
            git(repo, "reset", "--hard", pre_sha)
            result["status"] = "verify_failed"
            if vtimeout:
                result["detail"] = "verify command timed out"
            else:
                result["detail"] = "verify command exited " + str(vcode)
            combined = (verr + "\n" + vout).strip()
            result["tail"] = tail_lines(combined) if combined else "(no output)"
            result["head"] = head_sha(repo)
            return result
        result["verify"] = "passed"
    result["head"] = head_sha(repo)
    result["status"] = "harvested"
    result["detail"] = "cherry-picked onto master"
    result["cleanup"] = cleanup_branch(repo, branch)
    return result


def run_dashboards(repo: Path) -> dict:
    """Run the once-per-batch dashboard trio; fail closed on any step."""
    report: dict = {"steps": []}
    for step in DASHBOARD_STEPS:
        name = Path(step[0]).name
        if not (repo / step[0]).is_file():
            report["steps"].append({"step": name, "code": 127,
                                   "detail": "script missing"})
            report["status"] = "failed"
            return report
        timeout = (GATE_TIMEOUT_S if name == "check_all_dashboards.py"
                   else DASHBOARD_TIMEOUT_S)
        code, out, err, timed_out = run_cmd(
            [sys.executable] + step, repo, timeout)
        entry = {"step": name, "code": code,
                 "timed_out": timed_out,
                 "tail": tail_lines(out + "\n" + err, 5)}
        report["steps"].append(entry)
        if timed_out or code != 0:
            report["status"] = "failed"
            return report
    report["status"] = "ok"
    return report


def commit_dashboard_refresh(repo: Path) -> dict:
    """Commit the dashboard refresh if it dirtied tracked files."""
    code, status, _ = git(repo, "status", "--porcelain=v1",
                          "--", "docs/reports", "TODO.md")
    if code != 0:
        return {"committed": False, "detail": "cannot inspect tree"}
    if not status.strip():
        return {"committed": False, "detail": "tree clean"}
    code, _, err = git(repo, "add", "--", "docs/reports", "TODO.md")
    if code != 0:
        return {"committed": False, "detail": "git add failed: " + err}
    code, _, err = git(repo, "status", "--porcelain=v1", "--cached")
    if code != 0:
        return {"committed": False, "detail": "cannot inspect index"}
    code, out, err = git(repo, "commit", "-m",
                         "chore(dashboards): post-harvest dashboard refresh")
    if code != 0:
        return {"committed": False, "detail": "git commit failed: " + err}
    return {"committed": True, "sha": out.strip().splitlines()[0]}


def update_golden_build(repo: Path, golden_dir: Path) -> dict:
    """Atomically refresh the golden APFS CoW build template (macOS)."""
    src = repo / ".build"
    if not src.is_dir():
        return {"updated": False, "detail": ".build absent; skipped"}
    staging = golden_dir.parent / (golden_dir.name + ".staging")
    try:
        if staging.exists():
            shutil.rmtree(staging)
        code, _, err, timed_out = run_cmd(
            ["/bin/cp", "-Rc", str(src), str(staging)], repo, 600)
        if timed_out or code != 0:
            shutil.rmtree(staging, ignore_errors=True)
            return {"updated": False,
                    "detail": "cp -Rc failed: " + tail_lines(err, 5)}
        os.replace(staging, golden_dir)
    except OSError as exc:
        shutil.rmtree(staging, ignore_errors=True)
        return {"updated": False, "detail": "golden swap failed: " + str(exc)}
    return {"updated": True, "detail": "golden template refreshed"}


def append_requeue(backlog: Path, repo: Path,
                   results: list[dict]) -> dict:
    """Append failed slots as retained-author fix tasks (JSONL)."""
    requeueable = {"conflict", "verify_failed", "rejected_commit_msg",
                   "error"}
    tasks = [r for r in results if r.get("status") in requeueable]
    if not tasks:
        return {"written": 0, "path": str(backlog)}
    try:
        backlog.parent.mkdir(parents=True, exist_ok=True)
        with backlog.open("a", encoding="utf-8") as handle:
            for item in tasks:
                record = {
                    "kind": "retained-author-fix",
                    "branch": item.get("branch"),
                    "status": item.get("status"),
                    "detail": item.get("detail"),
                    "files": item.get("files", []),
                    "repo": str(repo),
                    "ts": int(time.time()),
                }
                handle.write(json.dumps(record, sort_keys=True) + "\n")
    except OSError as exc:
        return {"written": 0, "path": str(backlog),
                "error": "cannot append backlog: " + str(exc)}
    return {"written": len(tasks), "path": str(backlog)}


def parse_remote_presets(raw: str | None) -> list[str]:
    """Split a comma-separated preset list; fail closed on blanks."""
    if not raw:
        return []
    return [part.strip() for part in raw.split(",") if part.strip()]


def build_preset_job(preset: str, short_sha: str) -> tuple[str, str]:
    """Return (label, cmd) for one remote preset; raise ValueError if unknown.

    Pixel presets are ``pixel-<variant>-<way>`` (variant short name, way is
    the trailing dash component). ``verify`` is the d5 foundation-triad
    verify job. Every label embeds the short HEAD so queue dedup is exact.
    """
    bundle = "/tmp/jvm-master-sync-" + short_sha + ".bundle"
    if preset == "verify":
        label = "d5-p0-verify-" + short_sha
        cmd = ("git fetch " + bundle + " refs/heads/master && "
               "git reset --hard FETCH_HEAD && "
               "python3 -m unittest "
               "tests.foundation.test_fleet_harvest_triad "
               "tests.foundation.test_supervisor_daemon_triad")
        return label, cmd
    if preset.startswith("pixel-"):
        core = preset[len("pixel-"):]
        if "-" not in core:
            raise ValueError("pixel preset needs <variant>-<way>: " + preset)
        short_variant, way = core.rsplit("-", 1)
        variant = PIXEL_VARIANT_BY_SHORT.get(short_variant)
        if variant is None:
            raise ValueError("unknown pixel variant in preset: " + preset)
        if not way:
            raise ValueError("pixel preset needs a way: " + preset)
        label = preset + "-" + short_sha
        cmd = ("bash scripts/pixel_remote_bootstrap.sh --variant " + variant +
               " --way " + way + " --repo-sync-bundle " + bundle +
               " --out-dir /tmp/" + preset + "-" + short_sha +
               " --timeout-s 18000")
        return label, cmd
    raise ValueError("unknown remote preset: " + preset)


def preset_already_queued(state: dict, preset: str, label: str,
                          short_sha: str) -> bool:
    """True when queued/running already covers preset@HEAD.

    Exact label match wins; otherwise the same HEAD plus the same preset
    name in one job's label/cmd counts as a duplicate. Never raises.
    """
    try:
        bands = (state.get("queued") or [], state.get("running") or [])
    except AttributeError:
        return False
    for band in bands:
        if not isinstance(band, list):
            continue
        for job in band:
            if not isinstance(job, dict):
                continue
            job_label = str(job.get("label", ""))
            if job_label == label:
                return True
            blob = job_label + "\n" + str(job.get("cmd", ""))
            if short_sha in blob and preset in blob:
                return True
    return False


def default_remote_run(argv: list[str], cwd: Path,
                       timeout: float) -> tuple[int | None, str, str, bool]:
    """Default remote-step runner (thin wrapper over run_cmd)."""
    return run_cmd(argv, cwd, timeout)


def default_queue_state(repo: Path) -> dict:
    """Read the live remote-queue state; fail closed to an empty state."""
    code, out, err, timed_out = run_cmd(
        [sys.executable, str(REPO / "scripts" / "remote_queue.py"),
         "list", "--json"], repo, REMOTE_QUEUE_TIMEOUT_S)
    if timed_out or code != 0:
        return {"queued": [], "running": [],
                "_error": err.strip() or "remote_queue list failed"}
    try:
        state = json.loads(out)
    except ValueError:
        return {"queued": [], "running": [],
                "_error": "remote_queue list is not JSON"}
    return state if isinstance(state, dict) else {"queued": [], "running": [],
                                                  "_error": "bad shape"}


def auto_enqueue_remote(repo: Path, short_sha: str, presets: list[str],
                        run_fn=None, queue_state_fn=None) -> dict:
    """Bundle master, rsync to the mac pool, enqueue missing presets.

    ``run_fn(argv, cwd, timeout)`` and ``queue_state_fn()`` are injectable
    so unit tests run hermetically with zero live SSH. Never raises and
    never touches landed commits: every failure becomes a warning entry.
    """
    report: dict = {"short_sha": short_sha, "bundle": "",
                    "bundle_ok": False, "rsync": {}, "enqueued": [],
                    "skipped_existing": [], "skipped": [], "warnings": []}
    run = run_fn or default_remote_run
    bundle = "/tmp/jvm-master-sync-" + short_sha + ".bundle"
    report["bundle"] = bundle
    try:
        try:
            if os.path.exists(bundle):
                os.remove(bundle)
        except OSError as exc:
            report["warnings"].append("cannot remove stale bundle: " +
                                      str(exc))
        code, _, err, timed_out = run(
            ["git", "bundle", "create", bundle, "refs/heads/master"],
            repo, REMOTE_BUNDLE_TIMEOUT_S)
        if timed_out or code != 0:
            detail = err.strip() if isinstance(err, str) and err.strip() \
                else "timeout"
            report["warnings"].append("git bundle create failed: " + detail)
            return report
        report["bundle_ok"] = True
        base = os.path.basename(bundle)
        for host in REMOTE_SYNC_HOSTS:
            try:
                code, _, err, timed_out = run(
                    [str(REPO / "scripts" / "remote_ssh.sh"),
                     "--timeout", str(REMOTE_RSYNC_TIMEOUT_S),
                     "--rsync", bundle, host + ":/tmp/" + base],
                    repo, REMOTE_RSYNC_TIMEOUT_S + 60)
            except Exception as exc:
                report["warnings"].append("rsync to " + host + " raised: " +
                                          str(exc))
                report["rsync"][host] = False
                continue
            ok = (not timed_out) and code == 0
            report["rsync"][host] = ok
            if not ok:
                report["warnings"].append(
                    "rsync to " + host + " failed: " + (err or "timeout"))
        if not any(report["rsync"].values()):
            report["warnings"].append(
                "no remote host received the bundle; skipping enqueue")
            return report
        try:
            state = queue_state_fn() if queue_state_fn else \
                default_queue_state(repo)
        except Exception as exc:
            state = {}
            report["warnings"].append("queue state unreadable: " + str(exc))
        if not isinstance(state, dict):
            report["warnings"].append(
                "queue state unreadable: unexpected shape")
            state = {}
        if isinstance(state.get("_error"), str) and state["_error"]:
            report["warnings"].append("queue list: " + state["_error"])
        for preset in presets:
            try:
                label, cmd = build_preset_job(preset, short_sha)
            except ValueError as exc:
                report["warnings"].append(str(exc))
                report["skipped"].append(preset)
                continue
            if preset_already_queued(state, preset, label, short_sha):
                report["skipped_existing"].append(label)
                continue
            try:
                code, _, err, timed_out = run(
                    [sys.executable,
                     str(REPO / "scripts" / "remote_queue.py"),
                     "enqueue", "--label", label, "--cmd", cmd,
                     "--host", "mac-pool"],
                    repo, REMOTE_QUEUE_TIMEOUT_S)
            except Exception as exc:
                report["warnings"].append("enqueue " + label + " raised: " +
                                          str(exc))
                continue
            if timed_out or code != 0:
                report["warnings"].append(
                    "enqueue " + label + " failed: " + (err or "timeout"))
                continue
            report["enqueued"].append(label)
    except Exception as exc:
        # Never roll back landed commits for a scheduling failure.
        report["warnings"].append("auto-enqueue aborted: " + str(exc))
    return report


def build_summary(results: list[dict], dashboards: dict | None,
                  golden: dict | None, requeue: dict | None,
                  dry_run: bool) -> str:
    """One crisp paragraph for Hydrogen: what landed, what needs a human."""
    harvested = sorted(r["branch"] for r in results
                       if r.get("status") == "harvested")
    attention = sorted(
        str(r.get("branch")) + " (" + str(r.get("status")) + ")"
        for r in results if r.get("status") not in
        ("harvested", "noop", "skipped", "would_harvest"))
    total = len(results)
    mode = "dry-run scan of " if dry_run else ""
    if total == 0:
        return ("Fleet harvest " + mode + "found no completed slots: "
                "nothing to merge, no dashboards touched, master untouched.")
    parts = [("Fleet harvest " + mode + "processed " + str(total) +
              " slot" + ("s" if total != 1 else "") + ": " +
              str(len(harvested)) + " harvested" +
              (" (" + ", ".join(harvested) + ")" if harvested else "") +
              ", " + str(total - len(harvested)) + " not merged.")]
    if attention:
        parts.append("Needs retained-author fix: " +
                     "; ".join(attention) + ".")
    if dashboards is not None:
        parts.append("Dashboards: " + str(dashboards.get("status")) + ".")
    if golden is not None and golden.get("updated"):
        parts.append("Golden build template refreshed.")
    if requeue is not None and requeue.get("written"):
        parts.append(str(requeue["written"]) + " task(s) requeued to " +
                     str(requeue.get("path")) + ".")
    return " ".join(parts)


def parse_args(argv: list[str] | None) -> argparse.Namespace:
    """CLI: --state-file XOR/plus repeatable --branch, plus batch options."""
    parser = argparse.ArgumentParser(
        description="Deterministic automated wave harvester.")
    parser.add_argument("--state-file", default=None,
                        help="fleet_wave_runner.py state JSON")
    parser.add_argument("--branch", action="append", default=[],
                        help="branch to harvest (repeatable)")
    parser.add_argument("--repo", default=".",
                        help="target repository root (default: cwd)")
    parser.add_argument("--verify-timeout-s", type=float, default=300,
                        help="per-slot verify command timeout (default 300)")
    parser.add_argument("--preland-gate", action="store_true", default=False,
                        help="run the diff-scoped Layer 3 pre-land checks "
                        "before harvesting each slot (default off)")
    parser.add_argument("--skip-dashboards", action="store_true",
                        help="skip the once-per-batch dashboard refresh")
    parser.add_argument("--update-golden-build", default=None,
                        help="refresh golden build template dir")
    parser.add_argument("--requeue-failures", default=None,
                        help="append failed slots to this backlog JSONL")
    parser.add_argument("--dry-run", action="store_true",
                        help="report what would happen; change nothing")
    parser.add_argument("--auto-enqueue-remote", action="store_true",
                        help="bundle master and enqueue remote presets "
                        "when the batch lands >= 1 commit")
    parser.add_argument("--remote-presets", default=DEFAULT_REMOTE_PRESETS,
                        help="comma-separated remote presets to enqueue "
                        "(default: " + DEFAULT_REMOTE_PRESETS + ")")
    args = parser.parse_args(argv)
    if not args.state_file and not args.branch:
        parser.error("one of --state-file or --branch is required")
    if args.verify_timeout_s is not None and args.verify_timeout_s <= 0:
        parser.error("--verify-timeout-s must be positive")
    return args


def main(argv: list[str] | None = None, run_fn=None,
         queue_state_fn=None) -> int:
    """Batch entrypoint: gate, harvest each slot, post-harvest once.

    ``run_fn``/``queue_state_fn`` inject the remote-scheduling seams for
    hermetic unit tests; the CLI always uses the live defaults.
    """
    try:
        args = parse_args(argv)
    except SystemExit as exc:
        if isinstance(exc.code, int):
            return exc.code
        return 2
    repo = Path(args.repo).resolve()
    if not (repo / ".git").exists():
        print(json.dumps({"ok": False,
                          "error": "not a git repo: " + str(repo)}))
        return 2
    try:
        slots = load_slots(Path(args.state_file)) if args.state_file else []
    except ValueError as exc:
        print(json.dumps({"ok": False, "error": str(exc)}))
        return 2
    for name in args.branch:
        slots.append({"branch": name})
    if args.dry_run:
        log("dry-run: no mutations will be made")
    else:
        ok, reason = ensure_clean_master(repo)
        if not ok:
            print(json.dumps({"ok": False, "error": reason}))
            return 1

    results: list[dict] = []
    pre_batch_sha = ""
    if not args.dry_run:
        pre_batch_sha = head_sha(repo)
    for slot in slots:
        branch = slot.get("branch") if isinstance(slot, dict) else None
        if not branch or not isinstance(branch, str):
            results.append({"branch": branch, "status": "error",
                            "detail": "slot has no branch name"})
            continue
        status = str(slot.get("status", "completed")
                     if isinstance(slot, dict) else "completed")
        if status not in COMPLETED_STATUSES:
            results.append({"branch": branch, "status": "skipped",
                            "detail": "slot status is " + status})
            continue
        try:
            verify_cmd = normalize_verify_cmd(slot.get("verify_cmd"))
        except ValueError as exc:
            results.append({"branch": branch, "status": "error",
                            "detail": "bad verify_cmd: " + str(exc)})
            continue
        log("harvesting " + branch)
        if args.dry_run:
            count, subjects = commits_ahead(repo, branch)
            if not branch_exists(repo, branch) or count < 0:
                results.append({"branch": branch, "status": "error",
                                "detail": "branch unreadable"})
            elif count == 0:
                results.append({"branch": branch, "status": "noop",
                                "detail": "no commits ahead of master"})
            elif [s for s in subjects if is_placeholder_subject(s)]:
                results.append({"branch": branch, "status":
                                "rejected_commit_msg",
                                "detail": "placeholder subject (dry-run)"})
            else:
                entry: dict = {"branch": branch, "status": "would_harvest",
                               "detail": "dry-run",
                               "commits": count,
                               "verify_cmd": verify_cmd}
                if args.preland_gate and _preflight is not None:
                    entry["preland_checks"] = \
                        _preflight.select_preland_checks(
                            slot_changed_files(repo, branch))
                results.append(entry)
            continue
        if args.preland_gate:
            # Branches with nothing ahead (or unreadable) skip the trial:
            # harvest_branch below reports noop/error accurately.
            ahead, _ = commits_ahead(repo, branch)
            if ahead > 0:
                slot_files = slot_changed_files(repo, branch)
                gate = run_preland_gate(repo, branch, slot_files,
                                        args.verify_timeout_s)
                if not gate.get("passed"):
                    failed = "; ".join(str(f.get("check"))
                                       for f in gate.get("failures", []))
                    results.append({"branch": branch,
                                    "status": "preland_gate_failed",
                                    "detail": "pre-land checks failed: "
                                    + failed,
                                    "checks": gate.get("checks", []),
                                    "failures": gate.get("failures", [])})
                    continue
        results.append(harvest_branch(repo, branch, verify_cmd,
                                      args.verify_timeout_s))

    harvested = [r for r in results if r.get("status") == "harvested"]
    dashboards: dict | None = None
    if harvested and not args.skip_dashboards and not args.dry_run:
        log("running once-per-batch dashboard refresh")
        dashboards = run_dashboards(repo)
        dashboards["commit"] = commit_dashboard_refresh(repo)
    elif args.skip_dashboards:
        dashboards = {"status": "skipped", "steps": []}

    golden: dict | None = None
    if args.update_golden_build and not args.dry_run:
        golden = update_golden_build(repo, Path(args.update_golden_build))

    # Note [INV-COMP-008 epoch (Speed S4)]: whenever the batch landed files
    # under compiler/RTS/CAS/ghcd/driver/bootstrap paths, drop the stale
    # golden-build snapshot and stamp the new epoch -- even when
    # --update-golden-build is unset -- so workers never inherit stale
    # artifacts.
    epoch_invalidation: dict | None = None
    if harvested and not args.dry_run and _preflight is not None:
        landed = landed_files_since(repo, pre_batch_sha)
        if landed and _preflight.needs_epoch_invalidation(landed):
            log("epoch-relevant files landed; invalidating golden-build")
            epoch_invalidation = invalidate_golden_epoch(repo, landed)

    requeue: dict | None = None
    if args.requeue_failures and not args.dry_run:
        requeue = append_requeue(Path(args.requeue_failures), repo, results)
    elif args.requeue_failures and args.dry_run:
        pending = [r for r in results if r.get("status") in
                   ("conflict", "verify_failed", "rejected_commit_msg",
                    "error")]
        requeue = {"written": 0, "path": args.requeue_failures,
                   "dry_run_pending": len(pending)}

    remote_enqueue: dict | None = None
    if args.auto_enqueue_remote and not args.dry_run and harvested:
        code, short_out, _ = git(repo, "rev-parse", "--short=9", "HEAD")
        short_sha = short_out.strip() if code == 0 else ""
        if not short_sha:
            remote_enqueue = {"bundle": "", "bundle_ok": False,
                              "rsync": {}, "enqueued": [],
                              "skipped_existing": [], "skipped": [],
                              "warnings": ["cannot read master HEAD; "
                                           "skipping remote enqueue"]}
            log("remote enqueue skipped: cannot read master HEAD")
        else:
            log("auto-enqueueing remote presets for " + short_sha)
            remote_enqueue = auto_enqueue_remote(
                repo, short_sha, parse_remote_presets(args.remote_presets),
                run_fn=run_fn, queue_state_fn=queue_state_fn)

    summary = build_summary(results, dashboards, golden, requeue,
                            args.dry_run)
    if remote_enqueue is not None:
        summary += (" Remote enqueue: " +
                    str(len(remote_enqueue.get("enqueued", []))) +
                    " enqueued (" +
                    ", ".join(remote_enqueue.get("enqueued", [])) + ")" +
                    (", skipped-existing: " + ", ".join(
                        remote_enqueue.get("skipped_existing", []))
                     if remote_enqueue.get("skipped_existing") else "") +
                    (", warnings: " +
                     "; ".join(remote_enqueue.get("warnings", []))
                     if remote_enqueue.get("warnings") else "") + ".")
    report = {"ok": True, "tool": "fleet_harvest", "repo": str(repo),
              "dry_run": bool(args.dry_run), "results": results,
              "harvested": sorted(r["branch"] for r in harvested),
              "dashboards": dashboards, "golden_build": golden,
              "requeue": requeue, "remote_enqueue": remote_enqueue,
              "epoch_invalidation": epoch_invalidation,
              "summary": summary}
    print(json.dumps(report, indent=2, sort_keys=True))
    log(summary)
    needs_attention = any(r.get("status") in
                          ("conflict", "verify_failed", "rejected_commit_msg",
                           "preland_gate_failed", "error")
                          for r in results)
    dashboards_failed = dashboards is not None and dashboards.get(
        "status") == "failed"
    if needs_attention or dashboards_failed:
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
