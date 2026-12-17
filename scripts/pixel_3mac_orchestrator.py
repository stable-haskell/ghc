#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""3-Mac sharded Pixel dispatcher (w255-07).

One entrypoint for sharded Pixel campaigns across exactly three Macs::

    pixel_3mac_orchestrator.py [--dry-run] dispatch --target <variant> --way <way>
    pixel_3mac_orchestrator.py [--dry-run] collect --target <variant> --way <way>
    pixel_3mac_orchestrator.py [--dry-run] dispatch --target <variant> --way <way> \\
        --failures-from <prior-merged-junit.xml> [--registered-names <names>] \\
        [--threads 6]
    pixel_3mac_orchestrator.py [--dry-run] dispatch --target <variant> --way <way> \\
        --only NAME [--only NAME ...] [--registered-names <names>] [--threads 6]
    pixel_3mac_orchestrator.py collect --target <variant> --way <way> \\
        --fail-only --no-ingest [--shard-xml ...]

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

Fail-only delta dispatch (partial reruns): ``dispatch
--failures-from <prior merged JUnit>`` derives exactly the prior
run's unexpected failures for the requested way -- never unexpected
passes (XPASS), expected/fragile failures, framework failures,
stat-failure bucket entries, or tests absent from the predecessor --
and dispatches them as repeated ``--only NAME`` words with
``--shard k/3 --threads 6`` through ``scripts/pixel.sh``.  Explicit
repeated ``--only NAME`` words select the same partial mode.  Both
forms are mutually exclusive, validate every name (unique, plain,
shell-safe, and a subset of ``--registered-names`` when given), and
refuse when any shard slice would be empty.  Fail-only jobs carry
distinct ``-failonly-`` queue labels and write ``failonly-out``
remotely; ``collect --fail-only`` (requires ``--no-ingest``) fetches
each delta shard and its sibling ``summary.txt`` into a fresh
private per-shard directory (a raw upstream delta is admissible
only with that freshly paired summary, never a stale flat one),
atomically publishes admitted XML to the legacy flat
``failonly-shard-N-junit.xml`` names, merges to
``failonly-merged-junit.xml``, and NEVER ingests or overwrites the
complete-run ``merged-junit.xml`` consumed by the monthly matrix.

Fail-closed contract (exit 2, nothing enqueued / nothing ingested):

* any host mentioning ``darwin-1`` (saturated Apple-VM host) refuses;
* anything but exactly 3 shards/hosts refuses;
* a missing, unreadable, malformed, nameless-testcase, or
  zero-testcase shard XML refuses before any merge or ingest;
* a malformed, incomplete (declared-vs-actual), duplicate-keyed, or
  wrong-shape ``--failures-from`` predecessor, an empty derived
  selection, a duplicate/unregistered/unsafe ``--only`` name, any
  empty fail-only shard slice, or ``collect --fail-only`` without
  ``--no-ingest`` refuses before any sync, enqueue, merge, or ingest.

Standard library only.  All SSH/queue/ingest side effects go through
the repository seams (``remote_ssh.sh``, ``remote_queue.py``,
``pixel_auto_ingest.py``); ``--dry-run`` prints the plan and runs
nothing.
"""

from __future__ import annotations

import argparse
import os
import re
import shlex
import subprocess
import sys
import tempfile
import xml.etree.ElementTree as ET
from datetime import datetime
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

#: Label segment + remote/local output names for partial fail-only
#: delta runs.  Deliberately distinct from the complete-run
#: ``pixel-out`` / ``merged-junit.xml`` names so a partial rerun can
#: never be mistaken for, merged into, or ingested over the complete
#: monthly matrix document.
FAILONLY_LABEL_MARK = "failonly"
FAILONLY_OUT_DIR = "failonly-out"
FAILONLY_MERGED_NAME = "failonly-merged-junit.xml"
FULL_MERGED_NAME = "merged-junit.xml"

#: Plain bare test-name shape (``T10582``, ``10queens``, ``Foo.bar-1``).
#: Anything outside this charset -- whitespace, quotes, shell
#: metacharacters, path separators, leading ``-``/``.`` -- refuses:
#: names travel into a remote shell command string, so the charset
#: itself is the injection barrier (quoting is defence in depth).
_ONLY_NAME_RE = re.compile(r"^[A-Za-z0-9_.+-]+$")

#: ``<test>(<way>)`` testcase-name shape, mirroring the ingestor;
#: the bare test part must not itself carry parens.
_TESTCASE_NAME_RE = re.compile(r"^(?P<test>[^()]+)\((?P<way>[^()]*)\)$")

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


def shard_label(target: str, way: str, k: int, rev: str,
                fail_only: bool = False) -> str:
    """Queue label for shard ``k``: ``pixel-<t>-<w>-shard-k-3-<sha>``.

    Fail-only (partial delta) shards insert a ``-failonly-`` segment
    (``pixel-<t>-<w>-failonly-shard-k-3-<sha>``) so queue listings and
    receipts can never confuse a partial rerun with a complete run.
    The default spelling is unchanged for existing callers.
    """
    if not 1 <= k <= N_SHARDS:
        fail("refusing: shard k=%r outside 1..%d" % (k, N_SHARDS))
    if fail_only:
        return "pixel-%s-%s-%s-shard-%d-3-%s" % (
            target, way, FAILONLY_LABEL_MARK, k, short_sha(rev))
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


def evidence_way(way: str) -> str:
    """JUnit evidence-way spelling for a requested ``--way``.

    ``scripts/pixel.sh`` normalises ``-O``/``-O1``/``O1`` to the
    driver way ``opt``; predecessor testcases carry the driver
    spelling, so fail-only derivation must compare against the same
    normalised word or it would silently derive an empty selection.
    """
    return {"-O": "opt", "-O1": "opt", "O1": "opt"}.get(way or "", way or "")


def _check_only_name(name, flag: str) -> str:
    """Validate one plain bare test name fail-closed; return it."""
    if not isinstance(name, str) or not name or name != name.strip():
        fail("refusing: %s %r is not a plain test name" % (flag, name))
    if (not _ONLY_NAME_RE.match(name) or ".." in name
            or name[0] in ("-", ".")):
        fail("refusing: %s %r is not a plain/shell-safe test name "
             "(want bare names matching %s, no leading -/. and no ..)"
             % (flag, name, _ONLY_NAME_RE.pattern))
    return name


def validate_selection_names(names, registered=None,
                             flag: str = "--only") -> tuple:
    """Validate a fail-only selection fail-closed; return sorted tuple.

    Refuses an empty selection, any non-string/blank/unsafe name,
    any duplicate, and (when ``registered`` is given as a set of
    names) any name absent from the registered set.  Sorting here
    mirrors the runner's shard slicing (sorted selection, shard
    ``k`` keeps indices ``i % N == k - 1``), so dispatch, dry-run
    plans, and the remote runner always agree on membership.
    """
    ordered = [_check_only_name(n, flag) for n in (names or [])]
    if not ordered:
        fail("refusing: empty %s selection; refusing a fail-only "
             "dispatch that would run nothing" % flag)
    seen = set()
    for name in ordered:
        if name in seen:
            fail("refusing: duplicate %s name %r; names must be unique"
                 % (flag, name))
        seen.add(name)
    if registered is not None:
        missing = sorted(seen - set(registered))
        if missing:
            fail("refusing: %d %s name(s) absent from the registered "
                 "names (first: %r); refusing an unregistered "
                 "fail-only selection" % (len(missing), flag, missing[0]))
    return tuple(sorted(seen))


def load_registered_names(path) -> frozenset:
    """Load a one-name-per-line registered-names file fail-closed.

    Refuses a missing/unreadable/non-UTF-8 file, an empty file, any
    blank or padded line, any unsafe-shaped name, and any duplicate
    (the registered set must be unique or subset validation would
    silently mask an epoch mix-up).
    """
    raw_path = str(path)
    try:
        text = Path(raw_path).read_text(encoding="utf-8")
    except (OSError, UnicodeDecodeError) as exc:
        fail("refusing: cannot read --registered-names %s: %s"
             % (raw_path, exc))
    lines = text.splitlines()
    if not lines:
        fail("refusing: --registered-names %s is empty" % raw_path)
    names = [_check_only_name(line, "--registered-names") for line in lines]
    seen = set()
    for name in names:
        if name in seen:
            fail("refusing: duplicate registered name %r in %s; "
                 "registered names must be unique" % (name, raw_path))
        seen.add(name)
    return frozenset(seen)


def shard_slice(names, k: int) -> tuple:
    """Sorted-selection shard ``k`` slice (``i % N == k - 1``).

    Mirrors ``run_upstream_runtests.apply_shard`` exactly so the
    dry-run plan and the local empty-slice refusal agree with what
    the remote runner will execute for ``--shard k/3``.
    """
    if not 1 <= k <= N_SHARDS:
        fail("refusing: shard k=%r outside 1..%d" % (k, N_SHARDS))
    return tuple(name for i, name in enumerate(sorted(names))
                 if i % N_SHARDS == k - 1)


def check_selection_shards(selection, flag: str = "--only") -> tuple:
    """Refuse fail-closed when any fail-only shard slice is empty."""
    for k in range(1, N_SHARDS + 1):
        if not shard_slice(selection, k):
            fail("refusing: %s selection of %d name(s) leaves shard "
                 "%d/%d empty (the runner fails closed on empty "
                 "shards); pass at least %d names"
                 % (flag, len(selection), k, N_SHARDS, N_SHARDS))
    return tuple(selection)


def _is_unexpected_failure(testcase) -> bool:
    """True iff ``testcase`` is an unexpected failure (ingest parity).

    First ``failure``/``error``/``skipped`` child wins, with the
    ``type``-substring order of ``testsuite_pixel_matrix`` /
    ``pixel_auto_ingest``: framework failures, unexpected passes,
    the separate stat-failure bucket, and expected/fragile failures
    are NOT unexpected failures; ``unexpected failure`` (matched
    before the ``expected fail`` substring it contains) and any
    other generic failure/error are.  Matching is case-insensitive
    over local tag names, so producer encodings the ingestor
    accepts classify identically here.
    """
    for child in testcase:
        local = child.tag.rsplit("}", 1)[-1]
        if local == "skipped":
            return False
        if local not in ("failure", "error"):
            continue
        ftype = " ".join(
            (child.get("type") or "").casefold().replace("-", " ")
            .replace("_", " ").split())
        compact = ftype.replace(" ", "")
        if "framework" in ftype:
            return False
        if "unexpected pass" in ftype or compact in ("xpass",
                                                     "unexpectedpass"):
            return False
        if "unexpected failure" in ftype:
            return True
        if "stat failure" in ftype:
            return False
        if "expected fail" in ftype or "fragile" in ftype:
            return False
        return True
    return False


def unexpected_failure_names(path, way: str, registered=None) -> tuple:
    """Derive exactly the unexpected failures of a prior merged JUnit.

    Validates the predecessor fail-closed first (via
    :func:`validate_shard_xml`: readable, well-formed JUnit,
    named testcases, declared-vs-actual completeness), then refuses
    malformed ``<test>(<way>)`` names and duplicate ``(test, way)``
    keys.  Only testcases whose evidence way matches the requested
    way (normalised like ``pixel.sh``) and which classify as
    unexpected failures are selected; XPASS, expected/fragile,
    framework, stat-bucket, skipped, passing, other-way, and absent
    tests are never selected.  The selection is validated unique,
    plain-name-shaped, non-empty, and (when ``registered`` is
    given) a subset of the registered names.  Returns the sorted
    bare test names (way suffix stripped).
    """
    raw_path = str(path)
    try:
        validate_shard_xml(raw_path)
    except ValueError as exc:
        fail("refusing: --failures-from %s: %s" % (raw_path, exc))
    try:
        root = ET.fromstring(Path(raw_path).read_bytes())
    except (OSError, ET.ParseError) as exc:
        fail("refusing: --failures-from %s: cannot parse: %s"
             % (raw_path, exc))
    wanted = evidence_way(way)
    seen_keys = set()
    selected = []
    for testcase in root.iter():
        if testcase.tag.rsplit("}", 1)[-1] != "testcase":
            continue
        name = testcase.get("name") or ""
        match = _TESTCASE_NAME_RE.match(name)
        if match:
            test, entry_way = match.group("test"), match.group("way")
            if not entry_way:
                fail("refusing: --failures-from %s: testcase %r has "
                     "an empty way suffix" % (raw_path, name))
        elif "(" in name or ")" in name:
            fail("refusing: --failures-from %s: testcase name %r has "
                 "a malformed way suffix (want <test>(<way>))"
                 % (raw_path, name))
        else:
            test = name
            entry_way = testcase.get("classname") or "normal"
        key = (test, entry_way)
        if key in seen_keys:
            fail("refusing: --failures-from %s: duplicate testcase "
                 "%r; a merged predecessor must carry each "
                 "(test, way) once" % (raw_path, name))
        seen_keys.add(key)
        if entry_way != wanted:
            continue
        if _is_unexpected_failure(testcase):
            selected.append(test)
    return validate_selection_names(
        selected, registered=registered, flag="--failures-from")


def resolve_failonly_selection(args) -> tuple:
    """Resolve the fail-only selection for ``dispatch`` fail-closed.

    ``--failures-from`` and repeated ``--only`` are mutually
    exclusive.  ``--registered-names`` (when given) is always loaded
    and uniqueness-checked, even for a full dispatch, so a malformed
    registry refuses before any sync.  Returns ``()`` for a full
    (complete-run) dispatch; a non-empty selection must leave no
    shard slice empty.
    """
    failures_from = getattr(args, "failures_from", None)
    only = getattr(args, "only", None)
    if failures_from and only:
        fail("refusing: --failures-from and --only are mutually "
             "exclusive (pass one selection source)")
    registered = None
    if getattr(args, "registered_names", None):
        registered = load_registered_names(args.registered_names)
    if failures_from:
        selection = unexpected_failure_names(
            failures_from, args.way, registered=registered)
        return check_selection_shards(selection, flag="--failures-from")
    if only:
        selection = validate_selection_names(only, registered=registered)
        return check_selection_shards(selection)
    return ()


def build_remote_cmd(target: str, way: str, rev: str, k: int,
                     remote_dir: str, threads=None, only_names=None,
                     out_dir_name: str = "pixel-out") -> str:
    """Remote shell command for shard ``k`` (single-quoted, queue-ready).

    Runs ``scripts/pixel.sh`` inside ``.#pixel-runner`` with
    ``--shard k/3 --threads N``; ``JAVA_TOOL_OPTIONS=-Xmx4g`` heap-bounds the
    ``ResidentSourceWorker`` pool JVM.  All three markers
    (``.#pixel-runner``, ``ResidentSourceWorker``, ``-Xmx4g``) are load
    bearing: the queue preflight lints the command text, and the
    regression triad pins their presence.

    When ``only_names`` is given (fail-only delta), every name is
    re-validated plain/shell-safe here and emitted as a repeated
    ``--only NAME`` word before ``--shard k/3`` (the runner slices
    the sorted selection itself); ``out_dir_name`` then selects the
    distinct ``failonly-out`` remote output directory.  Defaults
    preserve the complete-run command byte-for-byte.
    """
    if not 1 <= k <= N_SHARDS:
        fail("refusing: shard k=%r outside 1..%d" % (k, N_SHARDS))
    if out_dir_name not in ("pixel-out", FAILONLY_OUT_DIR):
        fail("refusing: unknown shard out dir %r (want pixel-out or %s)"
             % (out_dir_name, FAILONLY_OUT_DIR))
    out_dir = "%s/shard-%d/%s" % (remote_dir.rstrip("/"), k, out_dir_name)
    only_words = ""
    if only_names:
        checked = validate_selection_names(only_names)
        only_words = " ".join("--only %s" % shlex.quote(n)
                              for n in checked) + " "
    inner = (
        "export JAVA_TOOL_OPTIONS=\"%s\"; "
        "echo warming %s; "
        "./scripts/pixel.sh %s@%s %s --out-dir %s -- %s--shard %d/%d --threads %d"
        % (WORKER_XMX, RESIDENT_WORKER_MAIN, target, rev, way,
           out_dir, only_words, k, N_SHARDS, resolve_shard_threads(threads)))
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


#: Exact attribute set of a raw upstream GHC ``<testsuite>`` header
#: (``testsuite/driver/junit.py``): nothing more, nothing less.
_RAW_SUITE_ATTRS = frozenset(
    {"id", "package", "tests", "failures", "errors", "timestamp"})

#: Canonical non-negative integer spelling (no sign/space/leading
#: zeroes), as ``str(int)`` / ``repr(int)`` emit upstream.
_CANON_INT_RE = re.compile(r"^(0|[1-9][0-9]*)$")

#: Upstream ``datetime.now().isoformat()`` timestamp shape.
_RAW_TIMESTAMP_RE = re.compile(
    r"^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}(\.\d+)?$")

#: ``failure``/``error`` ``type`` spellings ``junit.py`` emits, mapped
#: to the summary counter each kind must match exactly.
_RAW_FAILURE_KINDS = {
    "unexpected failure": "unexpfail",
    "unexpected pass": "unexppass",
    "stat failure": "stat",
    "fragile failure": "fragilefail",
}

#: Summary counter labels (``testlib.summary``), each exactly once.
_RAW_SUMMARY_COUNTERS = (
    ("total_tests", "total tests, which gave rise to"),
    ("total_cases", "test cases, of which"),
    ("skipped", "were skipped"),
    ("missing", "had missing libraries"),
    ("exp_pass", "expected passes"),
    ("exp_fail", "expected failures"),
    ("framework", "caused framework failures"),
    ("warnings", "caused framework warnings"),
    ("unexp_pass", "unexpected passes"),
    ("unexp_fail", "unexpected failures"),
    ("stat", "unexpected stat failures"),
    ("fragile", "fragile tests"),
)

#: Summary detail-section headings (``testlib.summary``) per kind.
_RAW_SECTION_HEADS = {
    "Unexpected passes:": "unexppass",
    "Unexpected failures:": "unexpfail",
    "Unexpected stat failures:": "stat",
    "Framework failures:": "framework",
}

_RAW_SECTION_ENTRY_RE = re.compile(
    r"^   .*?\s{2}(\S+) \[.*\] \(([^()]*)\)\s*$")


def _raw_fail(raw_path, message):
    raise ValueError("shard %s: raw GHC JUnit: %s" % (raw_path, message))


def _parse_raw_summary(raw_path, text) -> dict:
    """Parse the sibling ``summary.txt`` counters fail-closed.

    Each upstream counter line must appear exactly once with a
    canonical integer spelling; a missing or duplicated counter
    makes the summary ambiguous and refuses.
    """
    if text.count("SUMMARY for test run started at ") != 1:
        _raw_fail(raw_path, "summary.txt must carry exactly one "
                  "SUMMARY header; refusing an ambiguous summary")
    counters = {}
    for key, label in _RAW_SUMMARY_COUNTERS:
        hits = re.findall(r"^[ \t]*(\S+) %s[ \t]*$" % re.escape(label),
                          text, flags=re.MULTILINE)
        if len(hits) != 1:
            _raw_fail(raw_path, "summary.txt counter %r appears %d "
                      "times (want exactly 1); refusing an ambiguous "
                      "summary" % (label, len(hits)))
        if not _CANON_INT_RE.match(hits[0]):
            _raw_fail(raw_path, "summary.txt counter %r value %r is "
                      "not a canonical non-negative integer"
                      % (label, hits[0]))
        counters[key] = int(hits[0], 10)
    return counters


def _check_raw_summary_details(raw_path, text, counters, rows_by_kind):
    """Cross-check summary detail sections against emitted rows.

    When any upstream detail section (or the ``TEST=`` header) is
    present it must name exactly the emitted rows of that kind --
    a fake or dropped row cannot hide behind matching counters.
    Summaries carrying no sections at all are checked by counters
    and arithmetic only.
    """
    lines = text.splitlines()
    present = {head: _RAW_SECTION_HEADS[head]
               for head in _RAW_SECTION_HEADS
               if any(line.strip() == head for line in lines)}
    test_hits = re.findall(r'^TEST="(.*)"$', text, flags=re.MULTILINE)
    if len(test_hits) > 1:
        _raw_fail(raw_path, "summary.txt carries %d TEST= headers; "
                  "refusing an ambiguous summary" % len(test_hits))
    if not present and not test_hits:
        return
    entries = {kind: [] for kind in _RAW_SECTION_HEADS.values()}
    current = None
    for line in lines:
        stripped = line.strip()
        if stripped in _RAW_SECTION_HEADS:
            current = _RAW_SECTION_HEADS[stripped]
            continue
        if stripped.startswith("WARNING:"):
            current = None
            continue
        if line and line[0] not in " \t":
            # Any other unindented heading (e.g. Framework
            # warnings, which has no JUnit rows) ends the section.
            current = None
            continue
        if current is None or not stripped:
            continue
        if line.startswith("   "):
            match = _RAW_SECTION_ENTRY_RE.match(line)
            if not match:
                _raw_fail(raw_path, "summary.txt %s detail line %r "
                          "is not an upstream entry; refusing"
                          % (current, line))
            entries[current].append((match.group(1), match.group(2)))
    counter_of = {"unexppass": "unexp_pass", "unexpfail": "unexp_fail",
                  "stat": "stat", "framework": "framework"}
    for kind, counter in counter_of.items():
        want = counters[counter]
        if kind not in present.values():
            if want:
                _raw_fail(raw_path, "summary.txt lacks the detail "
                          "section for %d %s entries; refusing"
                          % (want, kind))
            continue
        got = entries[kind]
        if len(got) != len(set(got)) or set(got) != set(rows_by_kind[kind]):
            _raw_fail(raw_path, "summary.txt %s details do not match "
                      "the emitted rows; refusing" % kind)
    listed = [name for kind in counter_of
              for name, _way in rows_by_kind[kind]
              if not name.endswith(".T")]
    if test_hits:
        names = test_hits[0].split()
        if len(names) != len(set(names)) or set(names) != set(listed):
            _raw_fail(raw_path, "summary.txt TEST= header does not "
                      "match the listed unexpected results; refusing")
    elif present:
        _raw_fail(raw_path, "summary.txt detail sections without "
                  "the TEST= header are ambiguous; refusing")


def _validate_raw_ghc_shard(raw_path, root) -> int:
    """Validate a raw upstream GHC shard paired with ``summary.txt``.

    ``junit.py`` sets ``tests=total_tests`` but emits rows only for
    expected passes, unexpected failures/passes, stat failures,
    fragile failures and framework failures; expected failures,
    fragile passes and skipped ways are counter-only.  Admission
    therefore requires the exact upstream schema AND a sibling
    ``summary.txt`` (read-only; never modified, never synthesised
    from the XML) whose non-duplicated counters match the header
    and every emitted row kind, and whose case arithmetic
    ``total_cases == skipped + expected_passes + expected_failures
    + unexpected_passes + unexpected_failures +
    unexpected_stat_failures + fragile`` holds exactly.
    Framework failures/warnings are additive annotations in
    ``testlib`` (they do not consume a test case) and missing-lib
    tests are already counted under skipped, so neither enters
    the case identity.  Any deviation refuses fail-closed.
    """
    if root.tag != "testsuites":
        _raw_fail(raw_path, "root is <%s>, want <testsuites>" % root.tag)
    suites = list(root)
    if len(suites) != 1 or suites[0].tag != "testsuite":
        _raw_fail(raw_path, "want exactly one <testsuite> child")
    suite = suites[0]
    if set(suite.attrib) != _RAW_SUITE_ATTRS:
        _raw_fail(raw_path, "testsuite attributes %r, want exactly %r"
                  % (sorted(suite.attrib), sorted(_RAW_SUITE_ATTRS)))
    if suite.get("id") != "0" or suite.get("package") != "ghc":
        _raw_fail(raw_path, "testsuite id/package must be 0/ghc, got "
                  "%r/%r" % (suite.get("id"), suite.get("package")))
    header = {}
    for key in ("tests", "failures", "errors"):
        if not _CANON_INT_RE.match(suite.get(key) or ""):
            _raw_fail(raw_path, "testsuite %s=%r is not a canonical "
                      "non-negative integer" % (key, suite.get(key)))
        header[key] = int(suite.get(key), 10)
    stamp = suite.get("timestamp") or ""
    if not _RAW_TIMESTAMP_RE.match(stamp):
        _raw_fail(raw_path, "testsuite timestamp %r is not an "
                  "upstream isoformat timestamp" % stamp)
    try:
        datetime.fromisoformat(stamp)
    except ValueError:
        _raw_fail(raw_path, "testsuite timestamp %r does not parse"
                  % stamp)
    rows_by_kind = {"pass": [], "unexpfail": [], "unexppass": [],
                    "stat": [], "fragilefail": [], "framework": []}
    seen_keys = set()
    for testcase in suite:
        if testcase.tag != "testcase":
            _raw_fail(raw_path, "testsuite carries a non-testcase "
                      "<%s> child" % testcase.tag)
        if set(testcase.attrib) != {"classname", "name"}:
            _raw_fail(raw_path, "testcase attributes %r, want exactly "
                      "classname/name" % sorted(testcase.attrib))
        name = testcase.get("name") or ""
        way = testcase.get("classname") or ""
        match = _TESTCASE_NAME_RE.match(name)
        if not match or not match.group("way") or \
                match.group("way") != way:
            _raw_fail(raw_path, "testcase name/classname %r/%r is not "
                      "upstream <test>(<way>) shape" % (name, way))
        key = (name, way)
        if key in seen_keys:
            _raw_fail(raw_path, "duplicate testcase %r" % name)
        seen_keys.add(key)
        entry = (match.group("test"), way)
        children = list(testcase)
        if not children:
            rows_by_kind["pass"].append(entry)
            continue
        if len(children) != 1:
            _raw_fail(raw_path, "testcase %r carries %d outcome "
                      "children; refusing a fake row" % (name, len(children)))
        child = children[0]
        if list(child) or set(child.attrib) != {"type", "message"}:
            _raw_fail(raw_path, "testcase %r outcome is not one "
                      "upstream failure/error element" % name)
        ctype = child.get("type")
        if child.tag == "failure" and ctype in _RAW_FAILURE_KINDS:
            rows_by_kind[_RAW_FAILURE_KINDS[ctype]].append(entry)
        elif child.tag == "error" and ctype == "framework failure":
            rows_by_kind["framework"].append(entry)
        else:
            _raw_fail(raw_path, "testcase %r outcome <%s type=%r> is "
                      "not an upstream junit.py kind"
                      % (name, child.tag, ctype))
    summary_path = Path(raw_path).with_name("summary.txt")
    try:
        text = summary_path.read_text(encoding="utf-8")
    except (OSError, UnicodeDecodeError) as exc:
        _raw_fail(raw_path, "cannot read sibling summary.txt %s: %s; "
                  "refusing raw GHC evidence without its paired "
                  "summary" % (summary_path, exc))
    counters = _parse_raw_summary(raw_path, text)
    expect = {"pass": counters["exp_pass"],
              "unexpfail": counters["unexp_fail"],
              "unexppass": counters["unexp_pass"],
              "stat": counters["stat"],
              "framework": counters["framework"]}
    for kind, want in expect.items():
        got = len(rows_by_kind[kind])
        if got != want:
            _raw_fail(raw_path, "summary.txt counts %d %s but the "
                      "XML emits %d rows; refusing" % (want, kind, got))
    if len(rows_by_kind["fragilefail"]) > counters["fragile"]:
        _raw_fail(raw_path, "XML emits %d fragile failure rows but "
                  "summary.txt counts %d fragile tests; refusing"
                  % (len(rows_by_kind["fragilefail"]), counters["fragile"]))
    if header["tests"] != counters["total_tests"]:
        _raw_fail(raw_path, "header tests=%d but summary.txt total "
                  "tests is %d; refusing"
                  % (header["tests"], counters["total_tests"]))
    want_failures = (counters["unexp_fail"] + counters["unexp_pass"]
                     + counters["stat"])
    if header["failures"] != want_failures:
        _raw_fail(raw_path, "header failures=%d but unexpected "
                  "failure/pass/stat counts sum to %d; refusing"
                  % (header["failures"], want_failures))
    if header["errors"] != counters["framework"]:
        _raw_fail(raw_path, "header errors=%d but summary.txt "
                  "framework failures are %d; refusing"
                  % (header["errors"], counters["framework"]))
    want_cases = (counters["skipped"] + counters["exp_pass"]
                  + counters["exp_fail"] + counters["unexp_pass"]
                  + counters["unexp_fail"] + counters["stat"]
                  + counters["fragile"])
    if counters["total_cases"] != want_cases:
        _raw_fail(raw_path, "summary.txt test cases=%d but "
                  "skipped+passes+expected failures+unexpected+"
                  "fragile arithmetic gives %d; refusing"
                  % (counters["total_cases"], want_cases))
    _check_raw_summary_details(raw_path, text, counters, rows_by_kind)
    return sum(len(v) for v in rows_by_kind.values())


def validate_shard_xml(path) -> int:
    """Validate one shard JUnit fail-closed; return its testcase count.

    Refuses (``ValueError``) on a missing/unreadable file, malformed
    XML, a non-JUnit root, a nameless testcase, or zero testcases.
    Ordinary shards keep the strict declared ``tests`` == emitted
    rows check.  A shard carrying the exact raw upstream GHC header
    (``testsuite/driver/junit.py``) instead takes the narrow paired
    path in :func:`_validate_raw_ghc_shard`, which admits it only
    with a sibling ``summary.txt`` exactly accounting for the
    ``tests`` total; no other shard may use that path.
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
    # Narrow raw-GHC path: only the exact upstream header shape may
    # explain ``tests`` != rows, and only with its paired summary.
    # The attribute keys alone are not enough: an ordinary suite
    # carrying the same six keys under another id/package stays on
    # the generic ``tests`` == rows path below.
    if tag == "testsuites":
        suites = [e for e in root
                  if e.tag.rsplit("}", 1)[-1] == "testsuite"]
        if len(suites) == 1 and set(suites[0].attrib) == _RAW_SUITE_ATTRS \
                and suites[0].get("id") == "0" \
                and suites[0].get("package") == "ghc":
            return _validate_raw_ghc_shard(raw_path, root)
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
    """Bundle cleanly, sync to darwin-3/4/5, enqueue the 3 shard jobs.

    With ``--failures-from`` / repeated ``--only`` the dispatch is a
    partial fail-only delta: selection validation (incl. the
    predecessor XML and registered-names subset check) runs before
    any sync/enqueue -- dry-run included -- labels gain the
    ``-failonly-`` segment, remote outputs go to ``failonly-out``,
    and the remote command carries repeated ``--only NAME`` words
    with ``--shard k/3 --threads N``.
    """
    check_target_way(args.target, args.way)
    selection = resolve_failonly_selection(args)
    fail_only = bool(selection)
    hosts = check_hosts(args.hosts or list(MAC_HOSTS))
    if not REMOTE_QUEUE.is_file():
        fail("refusing: missing queue helper %s" % REMOTE_QUEUE)
    check_tree_clean(args.allow_dirty)
    rev = resolve_rev(args.rev)
    remote_dir = args.remote_dir or ("~/jvm-ghc-pixel-%s" % short_sha(rev))
    plans = []
    for k, host in enumerate(hosts, start=1):
        label = shard_label(args.target, args.way, k, rev,
                            fail_only=fail_only)
        cmd = build_remote_cmd(
            args.target, args.way, rev, k, remote_dir,
            threads=getattr(args, "threads", None),
            only_names=selection or None,
            out_dir_name=FAILONLY_OUT_DIR if fail_only else "pixel-out")
        enqueue = build_enqueue_argv(label, host, cmd, args.priority,
                                     args.timeout_s)
        sync = build_sync_argv(host, remote_dir)
        plans.append((host, label, sync, enqueue))
    if args.dry_run:
        source = ("--failures-from %s" % args.failures_from
                  if getattr(args, "failures_from", None)
                  else "--only" if selection else "full")
        print("DRY-RUN dispatch: target=%s way=%s rev=%s mode=%s "
              "only=%d source=%s"
              % (args.target, args.way, rev,
                 "failonly" if fail_only else "full",
                 len(selection), source))
        for k, (host, label, sync, enqueue) in enumerate(plans, start=1):
            print("HOST=%s LABEL=%s" % (host, label))
            if fail_only:
                print("ONLY shard-%d/%d: %s"
                      % (k, N_SHARDS, " ".join(shard_slice(selection, k))))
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


def _publish_admitted_xml(src, dest) -> None:
    """Atomically publish one admitted shard XML at its flat name.

    Bytes land in a temporary sibling first and ``os.replace``
    swaps them in, so readers never observe a partial flat shard
    and an unadmitted fetch can never reach ``dest`` at all.
    """
    dest_path = Path(dest)
    tmp_path = None
    try:
        fd, tmp_name = tempfile.mkstemp(
            prefix=".publish-", suffix=".tmp", dir=str(dest_path.parent))
        tmp_path = Path(tmp_name)
        with os.fdopen(fd, "wb") as out, open(src, "rb") as inp:
            while True:
                chunk = inp.read(65536)
                if not chunk:
                    break
                out.write(chunk)
        os.replace(tmp_path, dest_path)
        tmp_path = None
    except OSError as exc:
        fail("refusing: cannot publish admitted shard %s -> %s: %s"
             % (src, dest, exc))
    finally:
        if tmp_path is not None:
            tmp_path.unlink(missing_ok=True)


def cmd_collect(args) -> int:
    """Pull, validate, merge, and ingest the 3 shard JUnit XMLs.

    ``--fail-only`` collects a partial delta instead: shards are
    fetched from ``failonly-out``, the merge lands in
    ``failonly-merged-junit.xml`` (never the complete-run
    ``merged-junit.xml``), and ingest is refused outright -- the
    flag REQUIRES ``--no-ingest`` (checked before any fetch, merge,
    or dry-run plan), so a partial run can never auto-ingest over
    the complete monthly matrix.
    """
    check_target_way(args.target, args.way)
    fail_only = bool(getattr(args, "fail_only", False))
    merged_name = FAILONLY_MERGED_NAME if fail_only else FULL_MERGED_NAME
    out_segment = FAILONLY_OUT_DIR if fail_only else "pixel-out"
    if fail_only and not args.no_ingest:
        fail("refusing: collect --fail-only is a partial delta run "
             "and must never ingest over the complete monthly "
             "matrix; pass --no-ingest")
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
    publish_map = {}
    if args.shard_xml:
        if len(args.shard_xml) != N_SHARDS:
            fail("refusing: --shard-xml wants exactly %d files, got %d"
                 % (N_SHARDS, len(args.shard_xml)))
        local_shards = [str(Path(p)) for p in args.shard_xml]
        # Local files bypass the remote output-directory choice. Keep
        # partial reports out of the full merge even with --no-ingest.
        if not fail_only:
            for raw in args.shard_xml:
                for path in (Path(raw), Path(raw).resolve()):
                    if (FAILONLY_OUT_DIR in path.parts
                            or path.name.startswith("failonly-shard-")
                            or path.name == FAILONLY_MERGED_NAME):
                        fail("refusing: partial shard requires "
                             "--fail-only --no-ingest: %s" % raw)
    else:
        if not REMOTE_SSH.is_file():
            fail("refusing: missing remote helper %s" % REMOTE_SSH)
        remote_dir = args.remote_dir or ""
        if not remote_dir.strip():
            fail("refusing: collect needs --remote-dir (or --shard-xml "
                 "for local shards)")
        # Remote shards (full and fail-only alike) land in a fresh
        # private per-run directory, one subdir per shard holding
        # that shard's own fetched junit + summary.txt pair.  A raw
        # GHC shard is only admissible with its sibling summary, so
        # fetching summaries separately per shard -- never reusing a
        # stale or cross-shard file already in out_dir -- is what
        # makes the pairing trustworthy for complete runs and for
        # upstream (raw) fail-only deltas alike.  Fail-only XMLs
        # keep the legacy flat ``failonly-shard-N-junit.xml`` visible
        # name, but only as an after-validation atomic publish
        # (see ``publish_map`` below); the ``failonly-shard-``
        # filename prefix also lets the full-collect guard refuse a
        # privately fetched partial if it is ever passed as a full
        # ``--shard-xml`` (as does a ``failonly-out`` ancestor).
        # Dry-run plans keep the legacy flat destination visible.
        run_dir = None
        if not args.dry_run:
            run_dir = Path(tempfile.mkdtemp(prefix="collect-",
                                            dir=out_dir))
        for k, host in enumerate(hosts, start=1):
            remote_junit = "%s/shard-%d/%s/junit.xml" \
                % (remote_dir.rstrip("/"), k, out_segment)
            remote_summary = "%s/shard-%d/%s/summary.txt" \
                % (remote_dir.rstrip("/"), k, out_segment)
            if args.dry_run:
                if fail_only:
                    dest = str(out_dir
                               / ("failonly-shard-%d-junit.xml" % k))
                    shard_summary = str(
                        out_dir / "collect-run" / ("shard-%d" % k)
                        / "summary.txt")
                else:
                    dest = str(out_dir / "collect-run"
                               / ("shard-%d" % k) / "junit.xml")
                    shard_summary = str(Path(dest).with_name(
                        "summary.txt"))
            else:
                shard_dir = run_dir / ("shard-%d" % k)
                shard_dir.mkdir()
                if fail_only:
                    dest = str(shard_dir
                               / ("failonly-shard-%d-junit.xml" % k))
                    publish_map[dest] = str(
                        out_dir / ("failonly-shard-%d-junit.xml" % k))
                else:
                    dest = str(shard_dir / "junit.xml")
                shard_summary = str(shard_dir / "summary.txt")
            fetches = [(remote_junit, dest, True),
                       (remote_summary, shard_summary, False)]
            for remote_path, fetch_dest, required in fetches:
                fetch = build_fetch_argv(host, remote_path, fetch_dest)
                if args.dry_run:
                    print("FETCH shard-%d: %s -> %s (host %s)"
                          % (k, remote_path, fetch_dest, host))
                    print("FETCH-CMD: " + " ".join(
                        shlex.quote(a) for a in fetch))
                else:
                    proc = subprocess.run(fetch, capture_output=True,
                                          text=True,
                                          timeout=SYNC_TIMEOUT_S + 60)
                    if proc.returncode != 0:
                        if not required:
                            # A generic shard has no summary.txt;
                            # tolerate its absence and let shard
                            # validation refuse a raw shard (which
                            # needs the pair) fail-closed instead.
                            Path(fetch_dest).unlink(missing_ok=True)
                            continue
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
                preview = Path(tmp) / merged_name
                try:
                    merge_shards([p for p, _ in checked], str(preview))
                    os.link(preview, out_dir / preview.name)
                except FileExistsError:
                    print("Preview not published, keeping existing %s"
                          % merged_name)
                except (OSError, ValueError) as exc:
                    fail("cannot preview local shards: %s" % exc)
        print("DRY-RUN collect: target=%s way=%s mode=%s shards=%s"
              % (args.target, args.way,
                 "failonly" if fail_only else "full",
                 ", ".join(local_shards)))
        print("MERGE: %s -> %s" % (", ".join(sorted(local_shards)),
                                   out_dir / merged_name))
        if args.no_ingest:
            print("INGEST: disabled by --no-ingest"
                  + (" (--fail-only partial run)" if fail_only else ""))
            return 0
        print("INGEST: %s --host local --remote-junit %s --variant %s "
              "--way %s" % (PIXEL_INGEST, out_dir / FULL_MERGED_NAME,
                            args.target, args.way))
        return 0
    checked = check_shard_completeness(local_shards)
    # Only now -- every shard admitted, summaries paired -- may a
    # fail-only XML reach its legacy flat visible name.  The summary
    # stays in the private per-shard directory.
    for private_xml, flat_xml in publish_map.items():
        _publish_admitted_xml(private_xml, flat_xml)
    merged = str(out_dir / merged_name)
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
    d.add_argument("--failures-from", default=None, metavar="XML",
                   help="prior merged JUnit: rerun exactly its "
                        "unexpected failures for --way as repeated "
                        "--only words (fail-only delta; distinct "
                        "-failonly- labels and failonly-out output; "
                        "never ingested). Mutually exclusive with "
                        "--only")
    d.add_argument("--only", action="append", default=None, metavar="NAME",
                   help="repeatable: --only NAME ... plain bare test "
                        "names to rerun partial (fail-only mode; "
                        "shell-safe names only). Mutually exclusive "
                        "with --failures-from")
    d.add_argument("--registered-names", default=None, metavar="FILE",
                   help="one registered test name per line (unique); "
                        "the fail-only selection must be a subset")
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
    c.add_argument("--fail-only", action="store_true",
                   help="partial fail-only delta collect: fetch "
                        "failonly-out shard JUnits and merge to "
                        "failonly-merged-junit.xml. Requires "
                        "--no-ingest; never ingests or overwrites "
                        "merged-junit.xml")
    c.set_defaults(func=cmd_collect)
    return parser


def main(argv=None) -> int:
    """Parse argv, run the subcommand, return its exit code."""
    args = build_parser().parse_args(argv)
    return int(args.func(args))


if __name__ == "__main__":
    sys.exit(main())
