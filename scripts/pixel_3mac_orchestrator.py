#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""3-Mac sharded Pixel dispatcher (w255-07).

One entrypoint for sharded Pixel campaigns across exactly three Macs::

    pixel_3mac_orchestrator.py [--dry-run] dispatch --target <variant> --way <way>
    pixel_3mac_orchestrator.py [--dry-run] collect --target <variant> --way <way>

``dispatch`` bundles the working tree cleanly, syncs it to
``aarch64-darwin-{3,4,5}.lan``, and enqueues one
``pixel-<target>-<way>-shard-k-3-<sha>`` job per shard via
``scripts/remote_queue.py``.  Every remote job runs inside the hermetic
``.#pixel-runner`` devShell with the ``ResidentSourceWorker`` compile
pool heap-bounded by ``-Xmx4g`` (via ``JAVA_TOOL_OPTIONS``) and carries
``--shard k/3 --threads 6`` (``PIXEL_THREADS``/``THREADS``/``--threads``
override) through ``scripts/pixel.sh``.

``collect`` pulls the three shard ``junit.xml`` files via
``scripts/remote_ssh.sh``, validates non-empty shard completeness
fail-closed, merges them deterministically via
``testsuite_pixel_matrix.merge_shard_junits`` (stdlib fallback when
the matrix module is unavailable), and ingests the merged document via
``scripts/pixel_auto_ingest.py`` (``--host local``).

Fail-closed contract (exit 2, nothing enqueued / nothing ingested):

* any host mentioning ``darwin-1`` (saturated Apple-VM host) refuses;
* anything but exactly 3 shards/hosts refuses;
* a missing, unreadable, malformed, nameless-testcase, or
  zero-testcase shard XML refuses before any merge or ingest.

Standard library only.  All SSH/queue/ingest side effects go through
the repository seams (``remote_ssh.sh``, ``remote_queue.py``,
``pixel_auto_ingest.py``); ``--dry-run`` prints the plan and runs
nothing.
"""

from __future__ import annotations

import argparse
import os
import shlex
import subprocess
import sys
import tempfile
import xml.etree.ElementTree as ET
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]
REMOTE_QUEUE = REPO / "scripts" / "remote_queue.py"
REMOTE_SSH = REPO / "scripts" / "remote_ssh.sh"
PIXEL_INGEST = REPO / "scripts" / "pixel_auto_ingest.py"

#: The only hosts a 3-way Pixel campaign may touch.  ``darwin-1`` is a
#: saturated Apple-VM host and MUST remain excluded.
MAC_HOSTS = (
    "aarch64-darwin-3.lan",
    "aarch64-darwin-4.lan",
    "aarch64-darwin-5.lan",
)

#: Substring whose presence in any host refuses the run fail-closed.
FORBIDDEN_HOST_MARK = "darwin-1"

N_SHARDS = 3

#: Heap bound for the resident compile pool (``ResidentSourceWorker``)
#: JVM on every shard.  Applied via ``JAVA_TOOL_OPTIONS`` so it covers
#: the worker JVM however the adapter pool spawns it.
WORKER_XMX = "-Xmx4g"

#: Default driver threads per shard (mirrors pixel_remote_bootstrap.sh).
DEFAULT_SHARD_THREADS = 6

#: Resident compile-pool entry point warmed inside every shard job.
RESIDENT_WORKER_MAIN = "ghcjvm.compiler.driver.ResidentSourceWorker"

#: Canonical pixel variants (``scripts/pixel.sh``) and ways
#: (``scripts/pixel_auto_ingest.py PIXEL_WAYS``).
KNOWN_VARIANTS = frozenset({
    "stock", "stock-stable-ghc", "temurin-jar", "graal-jar",
    "ghc-ng-ncg", "ghc-ng-llvm",
})
KNOWN_WAYS = frozenset({
    "normal", "optasm", "optllvm", "opt", "O1", "O2", "prof",
    "profasm", "profthreaded", "threaded1", "threaded2",
    "threaded2_O2", "ghci", "ghci-opt", "-O", "-O1",
})

SYNC_TIMEOUT_S = 900
ENQUEUE_TIMEOUT_S = 21600

#: Heavy untracked dirs that must never ride the tree sync (live runs
#: timed out at 900s shipping >1.2 GiB of agent scratch/oracle/worktrees).
RSYNC_EXCLUDES = (
    ".build/", "pixel-out/", ".git/", "dist-newstyle/", "agent-scratch/",
    "oracle/", ".worktrees/", ".muse/", ".cas/", "spikes/", "reports/",
    ".cache/",
)


def fail(message: str):
    """Fail closed with exit 2 (plans print nothing else on refusal)."""
    print("pixel_3mac_orchestrator: error: %s" % message, file=sys.stderr)
    raise SystemExit(2)


def check_hosts(hosts) -> list:
    """Validate the shard-host list fail-closed.

    Refuses when ``darwin-1`` appears anywhere, when the count is not
    exactly 3, when a host entry is blank, or when any host is outside
    the ``aarch64-darwin-{3,4,5}.lan`` allowlist (``MAC_HOSTS``).
    Returns the hosts as a list in shard order (shard ``k`` runs on
    the ``k``-th host; the default order pairs 1/3, 2/3, 3/3 with
    darwin-3/4/5).
    """
    ordered = [str(h) for h in (hosts or [])]
    for host in ordered:
        if not host.strip():
            fail("refusing: blank host in shard-host list %r" % (ordered,))
        if FORBIDDEN_HOST_MARK in host:
            fail("refusing: %r is excluded (saturated VM host); "
                 "3-Mac Pixel sharding runs strictly on %s"
                 % (host, ", ".join(MAC_HOSTS)))
    if len(ordered) != N_SHARDS:
        fail("refusing: want exactly %d shard hosts, got %d %r"
             % (N_SHARDS, len(ordered), ordered))
    if len(set(ordered)) != N_SHARDS:
        fail("refusing: shard hosts must be %d distinct Macs, got %r"
             % (N_SHARDS, ordered))
    for host in ordered:
        if host not in MAC_HOSTS:
            fail("refusing: %r is not an allowed shard host; 3-Mac "
                 "Pixel sharding runs strictly on %s (darwin-3/4/5 ONLY)"
                 % (host, ", ".join(MAC_HOSTS)))
    return ordered


def check_target_way(target: str, way: str) -> tuple:
    """Validate the pixel facet fail-closed (unknown spellings refuse)."""
    if (target or "") not in KNOWN_VARIANTS:
        fail("refusing: unknown --target %r (want one of: %s)"
             % (target, ", ".join(sorted(KNOWN_VARIANTS))))
    if (way or "") not in KNOWN_WAYS:
        fail("refusing: unknown --way %r (want one of: %s)"
             % (way, ", ".join(sorted(KNOWN_WAYS))))
    return target, way


def checked_full_sha(value, flag: str) -> str:
    """Validate an explicit full 40-hex commit SHA fail-closed.

    A short or mixed-case SHA is an epoch hazard: ``abc1234`` may name
    several commits and ``ABC...`` labels/syncs a different epoch dir
    than the same commit spelled lowercase, so shard labels, remote
    dirs, and ingest pins would silently disagree. Returns the
    canonical lowercase spelling.
    """
    rev = str(value).strip()
    if len(rev) != 40 or any(c not in "0123456789abcdef" for c in rev.lower()):
        fail("refusing: %s %r is not a full 40-hex commit SHA" % (flag, value))
    return rev.lower()


def resolve_rev(explicit_rev) -> str:
    """Resolve the campaign revision fail-closed (full 40-hex SHA)."""
    if explicit_rev:
        return checked_full_sha(explicit_rev, "--rev")
    try:
        proc = subprocess.run(
            ["git", "rev-parse", "HEAD"], capture_output=True, text=True,
            timeout=60, cwd=str(REPO))
    except (OSError, subprocess.TimeoutExpired) as exc:
        fail("refusing: cannot resolve HEAD: %s" % exc)
    if proc.returncode != 0 or not proc.stdout.strip():
        fail("refusing: cannot resolve HEAD (not a git checkout?)")
    return proc.stdout.strip()


def short_sha(rev: str) -> str:
    """First 9 hex digits of the campaign revision (label pin)."""
    return rev.strip()[:9]


def shard_label(target: str, way: str, k: int, rev: str) -> str:
    """Queue label for shard ``k``: ``pixel-<t>-<w>-shard-k-3-<sha>``."""
    if not 1 <= k <= N_SHARDS:
        fail("refusing: shard k=%r outside 1..%d" % (k, N_SHARDS))
    return "pixel-%s-%s-shard-%d-3-%s" % (target, way, k, short_sha(rev))


def check_tree_clean(allow_dirty: bool) -> None:
    """Refuse a dirty tree unless ``--allow-dirty`` (clean bundles only)."""
    try:
        proc = subprocess.run(
            ["git", "status", "--porcelain"], capture_output=True,
            text=True, timeout=60, cwd=str(REPO))
    except (OSError, subprocess.TimeoutExpired) as exc:
        fail("refusing: cannot inspect working tree: %s" % exc)
    if proc.returncode != 0:
        fail("refusing: cannot inspect working tree (exit %d)"
             % proc.returncode)
    if proc.stdout.strip() and not allow_dirty:
        fail("refusing: dirty working tree (pass --allow-dirty to "
             "override); refusing a non-clean delta bundle")


def resolve_shard_threads(explicit=None, env=None) -> int:
    """Shard ``--threads``: explicit > PIXEL_THREADS > THREADS > 6, fail-closed."""
    env = os.environ if env is None else env
    raw = explicit
    if raw is None or (isinstance(raw, str) and not raw.strip()):
        raw = env.get("PIXEL_THREADS") or env.get("THREADS") or DEFAULT_SHARD_THREADS
    try:
        value = int(str(raw).strip(), 10)
    except (TypeError, ValueError):
        fail("refusing: --threads %r is not a positive integer" % (raw,))
    if value < 1:
        fail("refusing: --threads %r must be >= 1" % (raw,))
    return value


def build_remote_cmd(target: str, way: str, rev: str, k: int,
                     remote_dir: str, threads=None) -> str:
    """Remote shell command for shard ``k`` (single-quoted, queue-ready).

    Runs ``scripts/pixel.sh`` inside ``.#pixel-runner`` with
    ``--shard k/3 --threads N``; ``JAVA_TOOL_OPTIONS=-Xmx4g`` heap-bounds the
    ``ResidentSourceWorker`` pool JVM.  All three markers
    (``.#pixel-runner``, ``ResidentSourceWorker``, ``-Xmx4g``) are load
    bearing: the queue preflight lints the command text, and the
    regression triad pins their presence.
    """
    if not 1 <= k <= N_SHARDS:
        fail("refusing: shard k=%r outside 1..%d" % (k, N_SHARDS))
    out_dir = "%s/shard-%d/pixel-out" % (remote_dir.rstrip("/"), k)
    inner = (
        "export JAVA_TOOL_OPTIONS=\"%s\"; "
        "echo warming %s; "
        "./scripts/pixel.sh %s@%s %s --out-dir %s -- --shard %d/%d --threads %d"
        % (WORKER_XMX, RESIDENT_WORKER_MAIN, target, rev, way,
           out_dir, k, N_SHARDS, resolve_shard_threads(threads)))
    return ("nix develop --ignore-environment .#pixel-runner --command "
            "bash -lc %s" % shlex.quote(inner))


def build_enqueue_argv(label: str, host: str, cmd: str, priority: str,
                       timeout_s: int) -> list:
    """``remote_queue.py enqueue`` argv for one shard job."""
    if priority not in ("P0", "P1", "P2"):
        fail("refusing: unknown --priority %r (want P0|P1|P2)" % (priority,))
    return [sys.executable, str(REMOTE_QUEUE), "enqueue",
            "--label", label, "--cmd", cmd, "--host", host,
            "--priority", priority, "--timeout-s", str(int(timeout_s))]


def build_sync_argv(host: str, remote_dir: str) -> list:
    """``remote_ssh.sh --rsync`` argv syncing the clean tree to one Mac."""
    argv = [str(REMOTE_SSH), "--timeout", str(SYNC_TIMEOUT_S),
            "--rsync", "-az", "--delete"]
    for pattern in RSYNC_EXCLUDES:
        argv += ["--exclude", pattern]
    argv += [str(REPO) + "/", host + ":" + remote_dir]
    return argv


def build_fetch_argv(host: str, remote_junit: str, dest: str) -> list:
    """``remote_ssh.sh --rsync`` argv pulling one shard ``junit.xml``."""
    return [str(REMOTE_SSH), "--timeout", str(SYNC_TIMEOUT_S),
            "--rsync", "-az", host + ":" + remote_junit, dest]


def validate_shard_xml(path) -> int:
    """Validate one shard JUnit fail-closed; return its testcase count.

    Refuses (``ValueError``) on a missing/unreadable file, malformed
    XML, a non-JUnit root, a nameless testcase, or zero testcases.
    """
    raw_path = str(path)
    try:
        raw = Path(raw_path).read_bytes()
    except OSError as exc:
        raise ValueError("shard %s: cannot read: %s" % (raw_path, exc))
    if not raw.strip():
        raise ValueError("shard %s: empty file; refusing" % raw_path)
    try:
        root = ET.fromstring(raw)
    except ET.ParseError as exc:
        raise ValueError("shard %s: malformed JUnit XML: %s"
                         % (raw_path, exc))
    tag = root.tag.rsplit("}", 1)[-1]
    if tag not in ("testsuite", "testsuites"):
        raise ValueError("shard %s: root is <%s>, want <testsuite> or "
                         "<testsuites>" % (raw_path, tag))
    count = 0
    for testcase in root.iter():
        if testcase.tag.rsplit("}", 1)[-1] != "testcase":
            continue
        name = testcase.get("name")
        if not name or not name.strip():
            raise ValueError("shard %s: testcase without a name; "
                             "refusing" % raw_path)
        count += 1
    if count == 0:
        raise ValueError("shard %s: zero testcases; refusing an empty "
                         "shard" % raw_path)
    # Declared-vs-actual completeness: a well-formed shard whose
    # ``tests`` attributes promise more cases than it carries is a
    # truncated/epoch-mismatched shard, not a healthy one. Refuse
    # before merge/ingest instead of silently understating the run.
    for suite in root.iter():
        if suite.tag.rsplit("}", 1)[-1] != "testsuite":
            continue
        declared = suite.get("tests")
        if declared is None:
            continue
        try:
            declared_n = int(declared.strip(), 10)
        except ValueError:
            raise ValueError("shard %s: tests=%r is not an integer; "
                             "refusing" % (raw_path, declared))
        actual_n = sum(1 for e in suite.iter()
                       if e.tag.rsplit("}", 1)[-1] == "testcase")
        if declared_n < 0 or declared_n != actual_n:
            raise ValueError(
                "shard %s: suite declares tests=%d but carries %d "
                "testcases; refusing a truncated shard"
                % (raw_path, declared_n, actual_n))
    return count


def check_shard_completeness(paths) -> list:
    """Validate the full 3-shard set fail-closed (count + per-file XML).

    Refuses unless exactly ``N_SHARDS`` distinct, non-empty, well-formed
    shard JUnit files are present.  Returns ``[(path, count)]`` in
    sorted-path order.
    """
    ordered = [str(p) for p in (paths or [])]
    if len(ordered) != N_SHARDS:
        fail("refusing: want exactly %d shard XMLs, got %d %r"
             % (N_SHARDS, len(ordered), ordered))
    if len(set(ordered)) != N_SHARDS:
        fail("refusing: shard XML paths must be %d distinct files, got "
             "%r" % (N_SHARDS, ordered))
    checked = []
    for path in sorted(ordered):
        try:
            count = validate_shard_xml(path)
        except ValueError as exc:
            fail(str(exc))
        checked.append((path, count))
    return checked


def merge_shards(paths, out_path: str) -> str:
    """Merge shard JUnits deterministically; return ``out_path``.

    Prefers ``testsuite_pixel_matrix.merge_shard_junits`` (FAIL-wins,
    byte-stable); falls back to an equivalent stdlib union when the
    matrix module is unavailable.  Raises ``ValueError`` on an empty
    merge or an unwritable output.
    """
    inputs = [str(p) for p in (paths or [])]
    try:
        sys.path.insert(0, str(REPO / "scripts"))
        from testsuite_pixel_matrix import (  # noqa: E402
            merge_shard_junits as _merge)
        try:
            return str(_merge(inputs, out_path))
        finally:
            try:
                sys.path.remove(str(REPO / "scripts"))
            except ValueError:
                pass
    except (ImportError, AttributeError):
        pass
    # Note [Stdlib merge fallback]: mirrors the matrix FAIL-wins union
    # (``FAIL > unexpected_pass > fail_expected > PASS > SKIPPED``;
    # ties keep the first sorted input; output sorted by (test, way))
    # so hermetic environments without the matrix module still merge
    # deterministically instead of refusing a healthy shard set.
    severity = {"FAIL": 4, "unexpected_pass": 3, "fail_expected": 2,
                "PASS": 1, "SKIPPED": 0}

    def outcome_of(elem) -> str:
        for child in elem:
            local = child.tag.rsplit("}", 1)[-1]
            if local in ("failure", "error"):
                typ = (child.get("type") or "")
                if "unexpected" in typ.lower().replace("-", "_").replace(
                        " ", "_"):
                    return "unexpected_pass"
                return "FAIL"
            if local == "skipped":
                return "SKIPPED"
        return "PASS"

    winners = {}
    for shard in sorted(inputs):
        try:
            root = ET.fromstring(Path(shard).read_bytes())
        except (OSError, ET.ParseError) as exc:
            raise ValueError("merge: cannot parse %s: %s" % (shard, exc))
        for elem in root.iter():
            if elem.tag.rsplit("}", 1)[-1] != "testcase":
                continue
            name = elem.get("name") or ""
            if not name.strip():
                raise ValueError("merge: %s holds a nameless testcase"
                                 % shard)
            key = (name, elem.get("classname") or "")
            rank = severity.get(outcome_of(elem), -1)
            if key not in winners or rank > winners[key][0]:
                import copy as _copy
                winners[key] = (rank, shard, _copy.deepcopy(elem))
    if not winners:
        raise ValueError("merge: %d shard file(s) hold no testcases; "
                         "refusing an empty merge" % len(inputs))
    suite = ET.Element("testsuite", {"name": "merged-shards"})
    failures = skipped = 0
    for key in sorted(winners):
        _rank, _shard, elem = winners[key]
        suite.append(elem)
        if elem.find("failure") is not None:
            failures += 1
        if elem.find("skipped") is not None:
            skipped += 1
    suite.set("tests", str(len(winners)))
    suite.set("failures", str(failures))
    suite.set("errors", "0")
    suite.set("skipped", str(skipped))
    doc = ET.Element("testsuites")
    doc.append(suite)
    try:
        ET.indent(doc)
    except (AttributeError, ValueError, TypeError):
        pass
    try:
        ET.ElementTree(doc).write(str(out_path), encoding="utf-8",
                                  xml_declaration=True)
    except (OSError, ValueError, TypeError) as exc:
        raise ValueError("merge: cannot write %s: %s" % (out_path, exc))
    return str(out_path)


def cmd_dispatch(args) -> int:
    """Bundle cleanly, sync to darwin-3/4/5, enqueue the 3 shard jobs."""
    check_target_way(args.target, args.way)
    hosts = check_hosts(args.hosts or list(MAC_HOSTS))
    if not REMOTE_QUEUE.is_file():
        fail("refusing: missing queue helper %s" % REMOTE_QUEUE)
    check_tree_clean(args.allow_dirty)
    rev = resolve_rev(args.rev)
    remote_dir = args.remote_dir or ("~/jvm-ghc-pixel-%s" % short_sha(rev))
    plans = []
    for k, host in enumerate(hosts, start=1):
        label = shard_label(args.target, args.way, k, rev)
        cmd = build_remote_cmd(args.target, args.way, rev, k, remote_dir,
                               threads=getattr(args, "threads", None))
        enqueue = build_enqueue_argv(label, host, cmd, args.priority,
                                     args.timeout_s)
        sync = build_sync_argv(host, remote_dir)
        plans.append((host, label, sync, enqueue))
    if args.dry_run:
        print("DRY-RUN dispatch: target=%s way=%s rev=%s"
              % (args.target, args.way, rev))
        for host, label, sync, enqueue in plans:
            print("HOST=%s LABEL=%s" % (host, label))
            print("SYNC: " + " ".join(shlex.quote(a) for a in sync))
            print("ENQUEUE: " + " ".join(shlex.quote(a) for a in enqueue))
        return 0
    for host, label, sync, enqueue in plans:
        if not args.no_sync:
            proc = subprocess.run(sync, capture_output=True, text=True,
                                  timeout=SYNC_TIMEOUT_S + 60)
            if proc.returncode != 0:
                tail = ((proc.stderr or proc.stdout or "").strip()
                        .splitlines())
                fail("sync to %s failed: %s"
                     % (host, tail[-1] if tail else "exit %d"
                        % proc.returncode))
        proc = subprocess.run(enqueue, capture_output=True, text=True,
                              timeout=120)
        if proc.returncode != 0:
            tail = ((proc.stderr or proc.stdout or "").strip()
                    .splitlines())
            fail("enqueue %s failed: %s"
                 % (label, tail[-1] if tail else "exit %d"
                    % proc.returncode))
        print("enqueued %s on %s" % (label, host))
    return 0


def cmd_collect(args) -> int:
    """Pull, validate, merge, and ingest the 3 shard JUnit XMLs."""
    check_target_way(args.target, args.way)
    if getattr(args, "commit", None):
        # Fail fast (even on --dry-run) on a short/mixed-case pin: the
        # ingest commit must name the same epoch as the shards.
        checked_full_sha(args.commit, "--commit")
    hosts = check_hosts(args.hosts or list(MAC_HOSTS))
    out_dir = Path(args.out_dir) if args.out_dir \
        else REPO / "pixel-out" / args.target
    if not args.dry_run:
        out_dir.mkdir(parents=True, exist_ok=True)
    local_shards = []
    if args.shard_xml:
        if len(args.shard_xml) != N_SHARDS:
            fail("refusing: --shard-xml wants exactly %d files, got %d"
                 % (N_SHARDS, len(args.shard_xml)))
        local_shards = [str(Path(p)) for p in args.shard_xml]
    else:
        if not REMOTE_SSH.is_file():
            fail("refusing: missing remote helper %s" % REMOTE_SSH)
        remote_dir = args.remote_dir or ""
        if not remote_dir.strip():
            fail("refusing: collect needs --remote-dir (or --shard-xml "
                 "for local shards)")
        for k, host in enumerate(hosts, start=1):
            remote_junit = "%s/shard-%d/pixel-out/junit.xml" \
                % (remote_dir.rstrip("/"), k)
            dest = str(out_dir / ("shard-%d-junit.xml" % k))
            fetch = build_fetch_argv(host, remote_junit, dest)
            if args.dry_run:
                print("FETCH shard-%d: %s -> %s (host %s)"
                      % (k, remote_junit, dest, host))
                print("FETCH-CMD: " + " ".join(
                    shlex.quote(a) for a in fetch))
            else:
                proc = subprocess.run(fetch, capture_output=True,
                                      text=True,
                                      timeout=SYNC_TIMEOUT_S + 60)
                if proc.returncode != 0:
                    tail = ((proc.stderr or proc.stdout or "").strip()
                            .splitlines())
                    fail("fetch shard-%d from %s failed: %s"
                         % (k, host, tail[-1] if tail else "exit %d"
                            % proc.returncode))
            local_shards.append(dest)
    if args.dry_run:
        if args.shard_xml:
            # Explicit local JUnits have a preview contract. Stage the
            # complete merge and publish only into an unused name, even
            # if another collector finishes while the preview is built.
            checked = check_shard_completeness(local_shards)
            out_dir.mkdir(parents=True, exist_ok=True)
            with tempfile.TemporaryDirectory(dir=out_dir) as tmp:
                preview = Path(tmp) / "merged-junit.xml"
                try:
                    merge_shards([p for p, _ in checked], str(preview))
                    os.link(preview, out_dir / preview.name)
                except FileExistsError:
                    print("Preview not published, keeping existing merged-junit.xml")
                except (OSError, ValueError) as exc:
                    fail("cannot preview local shards: %s" % exc)
        print("DRY-RUN collect: target=%s way=%s shards=%s"
              % (args.target, args.way, ", ".join(local_shards)))
        print("MERGE: %s -> %s" % (", ".join(sorted(local_shards)),
                                   out_dir / "merged-junit.xml"))
        if args.no_ingest:
            print("INGEST: disabled by --no-ingest")
            return 0
        print("INGEST: %s --host local --remote-junit %s --variant %s "
              "--way %s" % (PIXEL_INGEST, out_dir / "merged-junit.xml",
                            args.target, args.way))
        return 0
    checked = check_shard_completeness(local_shards)
    merged = str(out_dir / "merged-junit.xml")
    try:
        merge_shards([p for p, _n in checked], merged)
    except ValueError as exc:
        fail(str(exc))
    total = sum(n for _p, n in checked)
    print("merged %d shards (%d testcases) -> %s"
          % (len(checked), total, merged))
    if args.no_ingest:
        return 0
    if not PIXEL_INGEST.is_file():
        fail("refusing: missing ingest helper %s" % PIXEL_INGEST)
    ingest = [sys.executable, str(PIXEL_INGEST), "--host", "local",
              "--remote-junit", merged, "--variant", args.target,
              "--way", args.way, "--local-dir", str(out_dir)]
    if args.commit:
        ingest += ["--commit", checked_full_sha(args.commit, "--commit")]
    if args.skip_dashboard_refresh:
        ingest += ["--skip-dashboard-refresh"]
    try:
        proc = subprocess.run(ingest, capture_output=True, text=True,
                              timeout=3600)
    except (OSError, subprocess.TimeoutExpired) as exc:
        fail("ingest failed to run: %s" % exc)
    if proc.returncode != 0:
        tail = ((proc.stderr or proc.stdout or "").strip().splitlines())
        fail("ingest failed: %s" % (tail[-1] if tail else "exit %d"
                                    % proc.returncode))
    print(proc.stdout.strip().splitlines()[-1] if proc.stdout.strip()
          else "ingested %s" % merged)
    return 0


def build_parser() -> argparse.ArgumentParser:
    """CLI: ``dispatch`` / ``collect`` with shared ``--dry-run``."""
    # Note [Dry-run option placement]
    # argparse shares inherited Action objects. Setting the root default
    # on a shared action also sets the subcommand default, overwriting a
    # leading --dry-run when the subcommand namespace is merged.
    dry_help = ("print the plan without syncing, enqueueing, fetching or "
                "ingesting. Explicit --shard-xml inputs produce a local "
                "preview without replacing existing results.")
    parent = argparse.ArgumentParser(add_help=False)
    parent.add_argument("--dry-run", action="store_true",
                        default=argparse.SUPPRESS, help=dry_help)
    parser = argparse.ArgumentParser(
        description="3-Mac sharded Pixel dispatch + JUnit merge + "
                    "auto-ingest (darwin-3/4/5 only; darwin-1 excluded).")
    parser.add_argument("--dry-run", action="store_true", help=dry_help)
    sub = parser.add_subparsers(dest="subcommand", required=True)

    d = sub.add_parser("dispatch", parents=[parent],
                       help="sync the clean tree and enqueue 3 shard jobs")
    d.add_argument("--target", required=True, help="pixel variant key")
    d.add_argument("--way", required=True, help="testsuite way label")
    d.add_argument("--rev", default=None,
                   help="campaign revision (default: git HEAD)")
    d.add_argument("--hosts", nargs="*", default=None,
                   help="exactly 3 shard hosts "
                        "(default: darwin-3/4/5; darwin-1 refuses)")
    d.add_argument("--remote-dir", default=None,
                   help="remote workdir (default: "
                        "~/jvm-ghc-pixel-<sha>)")
    d.add_argument("--priority", default="P1", help="queue priority")
    d.add_argument("--timeout-s", type=int, default=ENQUEUE_TIMEOUT_S,
                   help="remote job timeout seconds")
    d.add_argument("--no-sync", action="store_true",
                   help="skip the rsync step (reuse a prior sync)")
    d.add_argument("--allow-dirty", action="store_true",
                   help="bundle despite a dirty tree (default: refuse)")
    d.add_argument("--threads", default=None,
                   help="driver threads per shard (default: "
                        "$PIXEL_THREADS/$THREADS or 6)")
    d.set_defaults(func=cmd_dispatch)

    c = sub.add_parser("collect", parents=[parent],
                       help="fetch, merge, and ingest the 3 shard JUnits")
    c.add_argument("--target", required=True, help="pixel variant key")
    c.add_argument("--way", required=True, help="testsuite way label")
    c.add_argument("--hosts", nargs="*", default=None,
                   help="exactly 3 shard hosts "
                        "(default: darwin-3/4/5; darwin-1 refuses)")
    c.add_argument("--remote-dir", default=None,
                   help="remote workdir holding shard-<k>/pixel-out/"
                        "junit.xml (or pass --shard-xml for local files)")
    c.add_argument("--shard-xml", nargs="*", default=None,
                   help="exactly 3 local shard junit.xml files "
                        "(hermetic mode; skips SSH)")
    c.add_argument("--out-dir", default=None,
                   help="local dir for shard + merged XML "
                        "(default: pixel-out/<target>)")
    c.add_argument("--commit", default=None,
                   help="ingest commit pin (default: ingestor HEAD)")
    c.add_argument("--no-ingest", action="store_true",
                   help="merge only; skip pixel_auto_ingest")
    c.add_argument("--skip-dashboard-refresh", action="store_true",
                   help="pass through to pixel_auto_ingest")
    c.set_defaults(func=cmd_collect)
    return parser


def main(argv=None) -> int:
    """Parse argv, run the subcommand, return its exit code."""
    args = build_parser().parse_args(argv)
    return int(args.func(args))


if __name__ == "__main__":
    sys.exit(main())
