#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Reconcile the 16-lane ``x86_64-linux-9`` remote fleet (w254-12).

Industrial CLI around ``scripts/remote_ssh.sh`` (``BatchMode=yes``,
non-interactive, bounded process groups) to:

- ``dispatch``: create up to 16 disjoint-path sparse worktrees under
  ``/build/fleet/`` on ``x86_64-linux-9`` (``slot-00`` .. ``slot-15``),
  each on its own branch, refusing slot-path collisions fail-closed.
- ``status``: poll every lane and write
  ``/tmp/jvm-ghc-events/remote-fleet-linux9.json`` atomically
  (temp file in the same directory + ``os.replace``). ``--json`` also
  prints the snapshot to stdout for Cockpit ingestion.
- ``harvest``: fetch finished lane branches back to the local
  integration owner via ``git bundle`` + ``--rsync`` fetch, with a
  ``git cherry-pick -n`` dry-run conflict guard in a throwaway
  worktree, refusing local path collisions fail-closed.

All remote traffic goes through ``scripts/remote_ssh.sh`` -- never raw
``ssh``/``scp`` -- so keepalives, ``BatchMode=yes`` and wall-clock
timeouts always apply. Every subcommand is fail-closed: on any error
the snapshot keeps zero lanes for the failed part and the process
exits nonzero with a one-line reason on stderr.

Usage::

    python3 scripts/fleet_remote_reconcile.py dispatch \\
        --tasks alpha,beta --base master [--slots 2] [--repo /build/ghc-jvm]
    python3 scripts/fleet_remote_reconcile.py status [--json]
    python3 scripts/fleet_remote_reconcile.py harvest [--branch ...] [--dry-run]
"""

from __future__ import annotations

import argparse
import datetime
import json
import os
import re
import shlex
import subprocess
import sys
import tempfile
from pathlib import Path

HOST = "x86_64-linux-9"
REMOTE_BASE = "/build/fleet"
MAX_SLOTS = 16
SNAPSHOT_PATH = Path("/tmp/jvm-ghc-events/remote-fleet-linux9.json")

_SLOT_RE = re.compile(r"^slot-(\d{2})$")
_BRANCH_RE = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._/-]{0,127}$")
_TASK_RE = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._-]{0,79}$")


def _utc_now_iso() -> str:
    try:
        return datetime.datetime.now(
            datetime.timezone.utc).isoformat(
            timespec="seconds").replace("+00:00", "Z")
    except Exception:
        return ""


def repo_root() -> Path:
    """Local repo root (the parent of ``scripts/``; never raises)."""
    try:
        return Path(__file__).resolve().parents[1]
    except Exception:
        return Path(".")


def remote_script() -> Path:
    """Path to ``scripts/remote_ssh.sh`` (never raises)."""
    return repo_root() / "scripts" / "remote_ssh.sh"


def slot_dir(slot: int) -> str:
    """Remote worktree path for *slot* (``/build/fleet/slot-NN``)."""
    return "%s/slot-%02d" % (REMOTE_BASE, int(slot))


def slot_branch(slot: int, slug: str) -> str:
    """Branch name for *slot* (always namespaced, disjoint per slot)."""
    return "fleet/linux9/slot-%02d/%s" % (int(slot), slug)


def validate_slot(slot: int) -> int:
    """Fail closed unless *slot* is in ``[0, MAX_SLOTS)``."""
    try:
        value = int(slot)
    except (TypeError, ValueError):
        raise ValueError("slot must be an integer, got %r" % (slot,))
    if value < 0 or value >= MAX_SLOTS:
        raise ValueError(
            "slot %d out of range [0, %d)" % (value, MAX_SLOTS))
    return value


def validate_slug(slug: str, *, kind: str = "slug") -> str:
    """Fail closed unless *slug* is a safe branch/task token."""
    text = str(slug or "").strip()
    if kind == "task":
        if not _TASK_RE.match(text):
            raise ValueError("unsafe task slug: %r" % (slug,))
    elif not _BRANCH_RE.match(text):
        raise ValueError("unsafe branch slug: %r" % (slug,))
    if ".." in text or text.startswith("/") or text.startswith("-"):
        raise ValueError("unsafe %s: %r" % (kind, slug))
    return text


def run_remote(remote_cmd: str, *, timeout_s: int = 120) -> tuple[int, str, str]:
    """Run one remote command via ``remote_ssh.sh`` (never raises).

    Returns ``(returncode, stdout, stderr)``; ``returncode == 124``
    mirrors the wrapper's timeout convention.
    """
    try:
        script = remote_script()
        if not script.exists():
            return (127, "", "remote_ssh.sh missing")
        proc = subprocess.run(
            ["timeout", str(max(1, int(timeout_s))), str(script),
             "--timeout", str(max(1, int(timeout_s))), HOST, remote_cmd],
            capture_output=True, text=True,
            timeout=max(1, int(timeout_s)) + 10)
        return (proc.returncode, proc.stdout or "", proc.stderr or "")
    except subprocess.TimeoutExpired:
        return (124, "", "local timeout after %ss" % timeout_s)
    except OSError as exc:
        return (127, "", "spawn failed: %s" % exc)
    except Exception as exc:
        return (1, "", "unexpected: %s" % exc)


def build_dispatch_script(*, repo: str, slot: int, branch: str,
                          base: str, sparse: list[str]) -> str:
    """Build the single remote shell provisioning one slot worktree.

    Disjoint by construction: aborts when the slot path already exists.
    """
    path = slot_dir(validate_slot(slot))
    branch = validate_slug(branch)
    base = validate_slug(base)
    dirs = [validate_slug(d) for d in (sparse or [])]
    set_cmd = ("git -C %s sparse-checkout set --no-cone %s && "
               % (shlex.quote(path),
                  " ".join(shlex.quote(d) for d in dirs))
               if dirs else "")
    return (
        "set -eu; "
        "repo=%s; path=%s; branch=%s; base=%s; "
        "git -C \"$repo\" rev-parse --show-toplevel >/dev/null; "
        "if [ -e \"$path\" ]; then echo SLOT_COLLISION:\"$path\" >&2; exit 3; fi; "
        "git -C \"$repo\" worktree add --no-checkout -b \"$branch\" "
        "\"$path\" \"$base\"; "
        "%s"
        "git -C \"$path\" checkout \"$branch\"; "
        "date +%%s > \"$path/.fleet-started\"; "
        "echo DISPATCH_OK:\"$path\":\"$branch\""
        % (shlex.quote(repo), shlex.quote(path), shlex.quote(branch),
           shlex.quote(base), set_cmd)
    )


def build_status_script(slots: list[int]) -> str:
    """Build one remote shell reporting all *slots* as ``SLOT|`` lines."""
    checked = [validate_slot(s) for s in slots]
    cases = " ".join(slot_dir(s) for s in checked)
    return (
        "set -eu; "
        "echo FLEET_BEGIN; "
        "for path in %s; do "
        "slot=\"${path##*/slot-}\"; "
        "if [ ! -e \"$path\" ]; then echo \"SLOT|$slot|missing||0|\"; continue; fi; "
        "branch=\"$(git -C \"$path\" rev-parse --abbrev-ref HEAD 2>/dev/null || echo '?')\"; "
        "task=\"$(cat \"$path/.fleet-task\" 2>/dev/null || echo '')\"; "
        "started=\"$(cat \"$path/.fleet-started\" 2>/dev/null || echo 0)\"; "
        "now=\"$(date +%%s)\"; "
        "case \"$started\" in ''|*[!0-9]*) started=0;; esac; "
        "if [ \"$started\" -gt 0 ]; then elapsed=$((now - started)); else elapsed=0; fi; "
        "if [ -f \"$path/.fleet-done\" ]; then state=finished; "
        "else state=active; fi; "
        "echo \"SLOT|$slot|$state|$branch|$elapsed|$task\"; "
        "done; "
        "echo FLEET_END"
        % cases
    )


def parse_status_text(text: str) -> list[dict]:
    """Parse ``SLOT|`` lines into lane dicts (never raises).

    Malformed lines are skipped; slot/branch/elapsed/state are sanitized
    and clamped to ``MAX_SLOTS`` lanes.
    """
    lanes: list[dict] = []
    try:
        lines = str(text or "").splitlines()
    except Exception:
        return lanes
    for line in lines:
        try:
            line = line.strip()
            if not line.startswith("SLOT|"):
                continue
            parts = line.split("|")
            if len(parts) < 6:
                continue
            slot = int(parts[1])
            if slot < 0 or slot >= MAX_SLOTS:
                continue
            state = parts[2].strip()[:32] or "unknown"
            branch = parts[3].strip()[:160]
            try:
                elapsed = max(0.0, float(parts[4].strip() or 0.0))
            except (TypeError, ValueError):
                elapsed = 0.0
            task = parts[5].strip()[:160]
            lanes.append({"slot": slot, "task": task, "branch": branch,
                          "elapsed_s": elapsed, "state": state})
        except (TypeError, ValueError):
            continue
    lanes.sort(key=lambda lane: lane["slot"])
    return lanes[:MAX_SLOTS]


def write_snapshot_atomic(lanes: list[dict],
                          path: Path | None = None) -> Path:
    """Write the fleet snapshot atomically (temp + ``os.replace``).

    Returns the snapshot path; raises ``OSError`` when unwritable (the
    caller turns that into a fail-closed nonzero exit, never a partial
    file: the temp file is unlinked on failure).
    """
    dest = Path(path) if path is not None else SNAPSHOT_PATH
    payload = {"host": HOST,
               "lanes": [dict(lane) for lane in (lanes or [])],
               "updated_at": _utc_now_iso(),
               "max_lanes": MAX_SLOTS}
    dest.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp = tempfile.mkstemp(prefix="remote-fleet-linux9-",
                                suffix=".json", dir=str(dest.parent))
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as handle:
            json.dump(payload, handle, indent=2, sort_keys=True)
            handle.write("\n")
        os.replace(tmp, dest)
    except BaseException:
        try:
            os.unlink(tmp)
        except OSError:
            pass
        raise
    return dest


def check_harvest_dest(dest: Path) -> Path:
    """Fail closed when the local harvest dest already exists."""
    try:
        resolved = Path(dest)
    except (TypeError, ValueError) as exc:
        raise ValueError("bad harvest dest: %s" % exc)
    if resolved.exists():
        raise FileExistsError(
            "harvest path collision (refusing to overwrite): %s" % resolved)
    return resolved


def cherry_pick_dry_run(*, repo: Path, integration_branch: str,
                        bundle: Path, timeout_s: int = 300) -> tuple[bool, str]:
    """Dry-run ``git cherry-pick -n`` of a bundle in a throwaway worktree.

    Returns ``(clean, detail)``: ``clean`` is True only when every
    commit from the bundle applies without conflict onto
    *integration_branch*. Never touches the checkout: the worktree is
    removed afterwards (best effort).
    """
    repo = Path(repo)
    worktree_parent = repo / ".build" / "fleet-harvest-tmp"
    try:
        worktree_parent.mkdir(parents=True, exist_ok=True)
    except OSError as exc:
        return (False, "cannot create tmp worktree dir: %s" % exc)
    try:
        fd, wt_name = tempfile.mkstemp(prefix="wt-",
                                       dir=str(worktree_parent))
        os.close(fd)
        os.unlink(wt_name)
    except OSError as exc:
        return (False, "cannot reserve tmp worktree name: %s" % exc)
    tmp_wt = Path(wt_name)
    if tmp_wt.exists():
        return (False, "harvest worktree collision: %s" % tmp_wt)
    try:
        listed = subprocess.run(
            ["git", "bundle", "list-heads", str(bundle)],
            capture_output=True, text=True, timeout=60)
        if listed.returncode != 0:
            return (False, "not a git bundle: %s" % bundle)
        tips = [ln.split()[-1] for ln in listed.stdout.splitlines()
                if ln.strip()]
        if not tips:
            return (False, "bundle has no heads: %s" % bundle)
        tip = tips[0]
        add = subprocess.run(
            ["git", "-C", str(repo), "worktree", "add", "--detach",
             str(tmp_wt), integration_branch],
            capture_output=True, text=True, timeout=120)
        if add.returncode != 0:
            return (False, "worktree add failed: %s"
                    % ((add.stderr or add.stdout or "").strip()[:220]))
        fetch = subprocess.run(
            ["git", "-C", str(tmp_wt), "fetch", str(bundle),
             "%s:refs/harvest/tip" % tip],
            capture_output=True, text=True, timeout=120)
        if fetch.returncode != 0:
            return (False, "bundle fetch failed: %s"
                    % ((fetch.stderr or fetch.stdout or "").strip()[:220]))
        base = subprocess.run(
            ["git", "-C", str(tmp_wt), "merge-base", "HEAD",
             "refs/harvest/tip"],
            capture_output=True, text=True, timeout=60)
        base_sha = (base.stdout or "").strip().splitlines()
        base_sha = base_sha[0].strip() if base_sha else ""
        if base.returncode != 0 or not base_sha:
            return (False, "no merge-base with %s" % integration_branch)
        pick = subprocess.run(
            ["git", "-C", str(tmp_wt), "cherry-pick", "-n",
             "%s..refs/harvest/tip" % base_sha],
            capture_output=True, text=True, timeout=timeout_s)
        if pick.returncode != 0:
            subprocess.run(
                ["git", "-C", str(tmp_wt), "cherry-pick", "--abort"],
                capture_output=True, text=True, timeout=60)
            detail = ((pick.stderr or pick.stdout or "").strip()[:220]
                      or "cherry-pick conflict")
            return (False, "conflict guard tripped: %s" % detail)
        subprocess.run(
            ["git", "-C", str(tmp_wt), "cherry-pick", "--quit"],
            capture_output=True, text=True, timeout=60)
        return (True, "clean: %s applies onto %s"
                % (bundle.name, integration_branch))
    except subprocess.TimeoutExpired:
        return (False, "harvest dry-run timed out")
    except OSError as exc:
        return (False, "git spawn failed: %s" % exc)
    finally:
        try:
            subprocess.run(
                ["git", "-C", str(repo), "worktree", "remove", "--force",
                 str(tmp_wt)],
                capture_output=True, text=True, timeout=120)
        except (OSError, subprocess.TimeoutExpired):
            pass


def cmd_status(*, as_json: bool, timeout_s: int = 120,
               out: Path | None = None) -> int:
    """Poll all lanes and rewrite the snapshot (fail-closed)."""
    rc, stdout, stderr = run_remote(
        build_status_script(list(range(MAX_SLOTS))), timeout_s=timeout_s)
    if rc != 0:
        sys.stderr.write(
            "fleet_remote_reconcile: status probe failed (rc=%d): %s\n"
            % (rc, (stderr or stdout or "ssh unreachable").strip()[:220]))
        try:
            write_snapshot_atomic([], path=out)
        except OSError as exc:
            sys.stderr.write(
                "fleet_remote_reconcile: snapshot write failed: %s\n" % exc)
        return 1
    lanes = parse_status_text(stdout)
    try:
        dest = write_snapshot_atomic(lanes, path=out)
    except OSError as exc:
        sys.stderr.write(
            "fleet_remote_reconcile: snapshot write failed: %s\n" % exc)
        return 1
    if as_json:
        print(json.dumps({"host": HOST, "lanes": lanes,
                          "updated_at": _utc_now_iso(),
                          "max_lanes": MAX_SLOTS},
                         indent=2, sort_keys=True))
    else:
        active = sum(1 for lane in lanes if lane["state"] == "active")
        print("remote-fleet %s: %d/%d lanes (%d active) -> %s"
              % (HOST, len(lanes), MAX_SLOTS, active, dest))
    return 0


def cmd_dispatch(*, slots: list[int], tasks: list[str], base: str,
                 repo: str, sparse: list[str], dry_run: bool,
                 timeout_s: int = 300) -> int:
    """Provision disjoint sparse worktrees, one branch per slot."""
    if len(slots) > MAX_SLOTS:
        sys.stderr.write(
            "fleet_remote_reconcile: at most %d slots per dispatch\n"
            % MAX_SLOTS)
        return 2
    if len(set(slots)) != len(slots):
        sys.stderr.write(
            "fleet_remote_reconcile: duplicate slots refused\n")
        return 2
    if len(tasks) != len(slots):
        sys.stderr.write(
            "fleet_remote_reconcile: need one --task per --slot "
            "(%d tasks for %d slots)\n" % (len(tasks), len(slots)))
        return 2
    try:
        checked_slots = [validate_slot(s) for s in slots]
        slugs = [validate_slug(t, kind="task") for t in tasks]
        base = validate_slug(base)
        sparse = [validate_slug(d) for d in (sparse or [])]
    except ValueError as exc:
        sys.stderr.write("fleet_remote_reconcile: %s\n" % exc)
        return 2
    failures = 0
    for slot, slug in zip(checked_slots, slugs):
        branch = slot_branch(slot, slug)
        script = build_dispatch_script(repo=repo, slot=slot, branch=branch,
                                       base=base, sparse=sparse)
        if dry_run:
            print("DRY-RUN slot-%02d task=%s branch=%s" % (slot, slug, branch))
            print("  %s" % script)
            continue
        rc, stdout, stderr = run_remote(script, timeout_s=timeout_s)
        if rc == 3 or "SLOT_COLLISION" in (stdout + stderr):
            sys.stderr.write(
                "fleet_remote_reconcile: slot-%02d path collision "
                "(refusing to overwrite)\n" % slot)
            failures += 1
            continue
        if rc != 0 or "DISPATCH_OK" not in stdout:
            sys.stderr.write(
                "fleet_remote_reconcile: slot-%02d dispatch failed "
                "(rc=%d): %s\n"
                % (slot, rc,
                   ((stderr or stdout) or "no output").strip()[:220]))
            failures += 1
            continue
        print("dispatched slot-%02d task=%s branch=%s" % (slot, slug, branch))
    return 1 if failures else 0


def cmd_harvest(*, branch: str, dest: str, integration_branch: str,
                dry_run: bool, timeout_s: int = 600) -> int:
    """Fetch one finished lane branch back locally with guards."""
    try:
        branch = validate_slug(branch)
        dest_path = check_harvest_dest(Path(dest))
    except (ValueError, FileExistsError) as exc:
        sys.stderr.write("fleet_remote_reconcile: %s\n" % exc)
        return 2
    safe_name = branch.replace("/", "_")
    remote_bundle = "%s/bundles/%s.bundle" % (REMOTE_BASE, safe_name)
    bundle_cmd = (
        "set -eu; mkdir -p %s/bundles; "
        "git bundle create %s %s"
        % (REMOTE_BASE, shlex.quote(remote_bundle), shlex.quote(branch))
    )
    if not dry_run:
        rc, stdout, stderr = run_remote(bundle_cmd, timeout_s=timeout_s)
        if rc != 0:
            sys.stderr.write(
                "fleet_remote_reconcile: remote bundle failed (rc=%d): %s\n"
                % (rc, ((stderr or stdout) or "no output").strip()[:220]))
            return 1
    else:
        print("DRY-RUN remote: %s" % bundle_cmd)
    if not dry_run:
        dest_path.parent.mkdir(parents=True, exist_ok=True)
        rsync = subprocess.run(
            [str(remote_script()), "--timeout", str(timeout_s), "--rsync",
             "-av", "%s:%s" % (HOST, remote_bundle), str(dest_path)],
            capture_output=True, text=True, timeout=timeout_s + 10)
        if rsync.returncode != 0 or not dest_path.exists():
            sys.stderr.write(
                "fleet_remote_reconcile: bundle fetch failed: %s\n"
                % ((rsync.stderr or rsync.stdout or "")
                   .strip()[:220] or "rsync error"))
            return 1
    else:
        print("DRY-RUN fetch: %s:%s -> %s" % (HOST, remote_bundle, dest_path))
        return 0
    clean, detail = cherry_pick_dry_run(repo=repo_root(),
                                        integration_branch=integration_branch,
                                        bundle=dest_path,
                                        timeout_s=timeout_s)
    print("harvest %s: %s" % ("CLEAN" if clean else "CONFLICT", detail))
    return 0 if clean else 1


def build_parser() -> argparse.ArgumentParser:
    """Argument parser for the reconciler CLI (pure, testable)."""
    ap = argparse.ArgumentParser(
        prog="fleet_remote_reconcile.py",
        description="Reconcile the 16-lane x86_64-linux-9 remote fleet.")
    sub = ap.add_subparsers(dest="cmd", required=True)
    dp = sub.add_parser("dispatch", help="provision sparse slot worktrees")
    dp.add_argument("--slot", action="append", default=[],
                    help="slot index (repeatable, 0-15)")
    dp.add_argument("--slots", default="",
                    help="comma range like 0-3,7 (alternative to --slot)")
    dp.add_argument("--task", action="append", default=[],
                    help="task slug per slot (repeatable, same order)")
    dp.add_argument("--base", default="master",
                    help="base ref for new slot branches")
    dp.add_argument("--repo", default="/build/ghc-jvm",
                    help="remote repo path containing the fleet mirror")
    dp.add_argument("--sparse", default="",
                    help="comma-separated sparse dirs (default: full checkout)")
    dp.add_argument("--dry-run", action="store_true")
    dp.add_argument("--timeout", type=int, default=300)
    st = sub.add_parser("status", help="poll lanes, rewrite snapshot")
    st.add_argument("--json", action="store_true",
                    help="print the snapshot JSON to stdout")
    st.add_argument("--out", default=str(SNAPSHOT_PATH),
                    help="snapshot destination path")
    st.add_argument("--timeout", type=int, default=120)
    hv = sub.add_parser("harvest", help="fetch a finished lane branch back")
    hv.add_argument("--branch", required=True,
                    help="remote branch to harvest")
    hv.add_argument("--dest", required=True,
                    help="local bundle destination (must not exist)")
    hv.add_argument("--integration-branch", default="master")
    hv.add_argument("--dry-run", action="store_true")
    hv.add_argument("--timeout", type=int, default=600)
    return ap


def parse_slots(slot_flags: list[str], slots_expr: str) -> list[int]:
    """Merge ``--slot`` repeats + ``--slots A-B,C`` into slot ints."""
    out: list[int] = []
    for raw in (slot_flags or []):
        out.append(validate_slot(str(raw).strip()))
    for chunk in str(slots_expr or "").split(","):
        chunk = chunk.strip()
        if not chunk:
            continue
        if "-" in chunk:
            lo_s, hi_s = chunk.split("-", 1)
            lo, hi = validate_slot(lo_s.strip()), validate_slot(hi_s.strip())
            if hi < lo:
                raise ValueError("inverted slot range: %r" % chunk)
            out.extend(range(lo, hi + 1))
        else:
            out.append(validate_slot(chunk))
    if len(out) > MAX_SLOTS:
        raise ValueError("at most %d slots" % MAX_SLOTS)
    return out


def main(argv: list[str] | None = None) -> int:
    """CLI entry point (returns process exit code; never raises)."""
    try:
        args = build_parser().parse_args(argv)
    except SystemExit as exc:
        return int(exc.code or 0)
    try:
        if args.cmd == "status":
            return cmd_status(as_json=bool(args.json),
                              timeout_s=int(args.timeout),
                              out=Path(args.out))
        if args.cmd == "dispatch":
            try:
                slots = parse_slots(args.slot, args.slots)
            except ValueError as exc:
                sys.stderr.write("fleet_remote_reconcile: %s\n" % exc)
                return 2
            if not slots:
                sys.stderr.write(
                    "fleet_remote_reconcile: no slots requested\n")
                return 2
            tasks = list(args.task or [])
            if len(tasks) == 1 and len(slots) > 1:
                tasks = ["%s-%d" % (tasks[0], s) for s in slots]
            sparse = [d.strip() for d in str(args.sparse or "").split(",")
                      if d.strip()]
            return cmd_dispatch(slots=slots, tasks=tasks, base=args.base,
                                repo=args.repo, sparse=sparse,
                                dry_run=bool(args.dry_run),
                                timeout_s=int(args.timeout))
        if args.cmd == "harvest":
            return cmd_harvest(branch=args.branch, dest=args.dest,
                               integration_branch=args.integration_branch,
                               dry_run=bool(args.dry_run),
                               timeout_s=int(args.timeout))
    except (BrokenPipeError, KeyboardInterrupt):
        return 130
    except Exception as exc:  # fail closed: never traceback to callers
        sys.stderr.write("fleet_remote_reconcile: %s\n" % exc)
        return 1
    sys.stderr.write("fleet_remote_reconcile: unknown command\n")
    return 2


if __name__ == "__main__":
    raise SystemExit(main())
