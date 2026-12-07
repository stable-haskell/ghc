#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Bounded, keepalive-enforced SSH/rsync wrapper for remote benchmark hosts.

Prevents multi-hour agent/worker hangs when laptops sleep or roam across VPN/LAN
interfaces by enforcing:
  1. Canonical hostname discipline (refuses hardcoded transient LAN/VPN IPv4s
     like ``10.0.0.34`` or ``-o HostName=10.x.y.z``; use ``aarch64-darwin-3.lan``
     or ``aarch64-darwin-4.lan``).
  2. Mandatory SSH keepalives & non-interactive fail-fast options:
     ``BatchMode=yes``, ``ConnectTimeout=10``, ``ServerAliveInterval=15``,
     ``ServerAliveCountMax=3``, ``TCPKeepAlive=yes`` (dead sockets drop in <=45s).
  3. Owned process-group wall-clock timeout (``start_new_session=True`` +
     ``SIGTERM`` -> ``SIGKILL`` group cleanup, default 300s, max 1800s for
     foreground commands; returns exit code 124 on timeout).
  4. ``--bg <remote_log>`` detached ``nohup`` mode for long builds/campaigns so
     no open SSH pipe is held across a 45-minute benchmark run.
"""
from __future__ import annotations

import argparse
import os
import posixpath
import re
import shlex
import signal
import subprocess
import sys
from typing import Sequence

MAX_FOREGROUND_TIMEOUT_SECS = 1800
DEFAULT_TIMEOUT_SECS = 300
KILL_GRACE_SECS = 10

SSH_KEEPALIVE_OPTS: tuple[str, ...] = (
    "-o", "BatchMode=yes",
    "-o", "IdentityAgent=none",
    "-o", "ConnectTimeout=10",
    "-o", "ServerAliveInterval=15",
    "-o", "ServerAliveCountMax=3",
    "-o", "TCPKeepAlive=yes",
)

# Note [x86_64-linux-9 builder wiring]: the canonical alias
# ``x86_64-linux-9`` (short form ``linux-9``) maps to the Hetzner NixOS
# builder at ``angerman@88.198.57.139``. Callers always pass the alias --
# never the raw IPv4 (which ``find_raw_ip_violation`` still refuses) --
# and the rewrite below substitutes the SSH target while pinning the
# builder key (``~/.ssh/id_rsa``, ``~`` expanded via
# ``os.path.expanduser``) plus non-interactive ``accept-new`` host-key
# policy. ``aarch64-darwin-{3,4,5}.lan`` handling is byte-identical to
# before: no rewrite, no ``-i``, no extra ``-o``.
LINUX_BUILDER_ALIAS = "x86_64-linux-9"
LINUX_BUILDER_SHORT_ALIAS = "linux-9"
LINUX_BUILDER_SSH_TARGET = "angerman@88.198.57.139"
LINUX_BUILDER_KEY_SRC = "~/.ssh/id_rsa"
LINUX_BUILDER_STRICT_HOST_KEY = "accept-new"

_LINUX_BUILDER_ALIASES = frozenset(
    {LINUX_BUILDER_ALIAS, LINUX_BUILDER_SHORT_ALIAS})


def linux_builder_key_path() -> str:
    """Builder SSH key path with ``~`` expanded (never raises on odd HOME)."""
    try:
        return os.path.expanduser(LINUX_BUILDER_KEY_SRC)
    except Exception:
        return LINUX_BUILDER_KEY_SRC


def normalize_host_alias(host: str) -> str:
    """Map ``linux-9`` to the canonical ``x86_64-linux-9`` (else identity)."""
    if host == LINUX_BUILDER_SHORT_ALIAS:
        return LINUX_BUILDER_ALIAS
    return host


def is_linux_builder_host(host: str) -> bool:
    """True for the linux-9 alias family (after short-alias normalization)."""
    try:
        return normalize_host_alias(host) == LINUX_BUILDER_ALIAS
    except Exception:
        return False


def resolve_ssh_host(host: str) -> tuple[str, tuple[str, ...]]:
    """Map a caller-facing host to ``(ssh_target, extra_opts)``.

    Linux-9 aliases resolve to the builder SSH target with ``-i <key>``
    plus ``StrictHostKeyChecking=accept-new``; every other host (in
    particular the ``aarch64-darwin-*.lan`` Macs) resolves to itself with
    no extra options, preserving existing behavior exactly.
    """
    if is_linux_builder_host(host):
        return (LINUX_BUILDER_SSH_TARGET,
                ("-i", linux_builder_key_path(),
                 "-o", "StrictHostKeyChecking="
                 + LINUX_BUILDER_STRICT_HOST_KEY))
    return (host, ())


def rewrite_rsync_host_token(token: str) -> tuple[str, bool]:
    """Rewrite a leading ``linux-9:``/``x86_64-linux-9:`` rsync host token.

    Returns ``(rewritten, changed)``; non-linux tokens (including every
    ``aarch64-darwin-*.lan`` form) are returned byte-identical.
    """
    if not isinstance(token, str):
        return (token, False)
    for alias in (LINUX_BUILDER_SHORT_ALIAS, LINUX_BUILDER_ALIAS):
        prefix = alias + ":"
        if token.startswith(prefix):
            return (LINUX_BUILDER_SSH_TARGET + ":"
                    + token[len(prefix):], True)
    return (token, False)

_RAW_IPV4_RE = re.compile(
    r"(?:^|@|HostName=)(\d{1,3}(?:\.\d{1,3}){3})(?:$|:|\s)",
    re.IGNORECASE,
)


def find_raw_ip_violation(tokens: Sequence[str]) -> str | None:
    """Return offending IPv4 literal if *tokens* hardcode a raw IP host."""
    for tok in tokens:
        m = _RAW_IPV4_RE.search(tok)
        if m:
            ip = m.group(1)
            if ip != "127.0.0.1":
                return ip
    return None


def build_remote_bg_script(remote_cmd: Sequence[str], remote_log: str) -> str:
    """Wrap *remote_cmd* in a detached ``nohup`` shell writing to *remote_log*."""
    joined = (
        remote_cmd[0]
        if len(remote_cmd) == 1
        else " ".join(shlex.quote(part) for part in remote_cmd)
    )
    quoted_cmd = shlex.quote(joined)
    quoted_log = shlex.quote(remote_log)
    log_dir = posixpath.dirname(remote_log)
    mkdir_prefix = f"mkdir -p {shlex.quote(log_dir)} && " if log_dir else ""
    # Note [O_APPEND & foreground-setup grouping for detached --bg logs]:
    # 1. Truncate first (`: >log`) and open stdout/stderr with `>>`
    #    (`O_APPEND`) so late writes on fd 1/2 (e.g., NixOS `/etc/profile`
    #    xterm title `\033]0;\a` emitted on shell exit) never seek-overwrite
    #    a `REMOTE_QUEUE_DONE` trailer appended via `>>log` (job-1594 RCA).
    # 2. Group `{ nohup ... & echo REMOTE_PID=$!; }` inside braces so `&&`
    #    binds tighter than `&` only inside the group; without braces,
    #    `mkdir && : >log && nohup ... &` backgrounds the entire `&&` list in
    #    a subshell that inherits sshd's stdout/stderr pipes and blocks `ssh`
    #    until the background job exits (job-1625/job-1626 120s launch
    #    timeout RCA).
    return (
        f"{mkdir_prefix}: >{quoted_log} && "
        f"{{ nohup bash -lc {quoted_cmd} >>{quoted_log} 2>&1 </dev/null & "
        "echo REMOTE_PID=$!; }"
    )


def run_bounded_process_group(argv: Sequence[str], timeout_secs: float) -> int:
    """Execute *argv* in its own process group with hard wall-time cleanup."""
    proc = subprocess.Popen(argv, start_new_session=True)
    try:
        return proc.wait(timeout=timeout_secs)
    except subprocess.TimeoutExpired:
        print(
            f"remote_ssh: timed out after {timeout_secs:g}s; "
            f"terminating process group pgid={proc.pid}",
            file=sys.stderr,
        )
        try:
            os.killpg(proc.pid, signal.SIGTERM)
        except ProcessLookupError:
            pass
        try:
            proc.wait(timeout=KILL_GRACE_SECS)
        except subprocess.TimeoutExpired:
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            proc.wait()
        return 124


USAGE = (
    "usage: remote_ssh.sh [--timeout SECS] [--bg REMOTE_LOG] <host> <cmd...>\n"
    "       remote_ssh.sh [--timeout SECS] --rsync <rsync_args...>"
)


def parse_cli(argv: Sequence[str]) -> tuple[float, str | None, bool, list[str]]:
    """Parse leading wrapper flags without swallowing ``-az`` / ``-c`` payload flags."""
    timeout = float(os.environ.get("REMOTE_SSH_TIMEOUT", DEFAULT_TIMEOUT_SECS))
    bg_log: str | None = None
    rsync_mode = False
    i = 0
    n = len(argv)
    while i < n:
        tok = argv[i]
        if tok in ("-h", "--help"):
            print(USAGE)
            raise SystemExit(0)
        if tok == "--":
            i += 1
            break
        if tok == "--rsync":
            rsync_mode = True
            i += 1
            continue
        if tok == "--timeout":
            if i + 1 >= n:
                raise ValueError("--timeout requires a value")
            timeout = float(argv[i + 1])
            i += 2
            continue
        if tok.startswith("--timeout="):
            timeout = float(tok.split("=", 1)[1])
            i += 1
            continue
        if tok == "--bg":
            if i + 1 >= n:
                raise ValueError("--bg requires a REMOTE_LOG path")
            bg_log = argv[i + 1]
            i += 2
            continue
        if tok.startswith("--bg="):
            bg_log = tok.split("=", 1)[1]
            i += 1
            continue
        if tok.startswith("-") and not rsync_mode:
            raise ValueError(f"unknown wrapper option {tok!r}")
        break
    return timeout, bg_log, rsync_mode, list(argv[i:])


def main(argv: Sequence[str] | None = None) -> int:
    raw_argv = list(sys.argv[1:] if argv is None else argv)
    try:
        timeout_secs, bg_log, rsync_mode, rest = parse_cli(raw_argv)
    except ValueError as exc:
        print(f"remote_ssh: {exc}\n{USAGE}", file=sys.stderr)
        return 2
    if not rest:
        print("remote_ssh: missing target host / arguments", file=sys.stderr)
        return 2
    if timeout_secs <= 0 or timeout_secs > MAX_FOREGROUND_TIMEOUT_SECS:
        print(
            f"remote_ssh: --timeout must be in (0, {MAX_FOREGROUND_TIMEOUT_SECS}] "
            f"(got {timeout_secs}); use --bg REMOTE_LOG for long remote jobs",
            file=sys.stderr,
        )
        return 2

    if rsync_mode:
        if bg_log is not None:
            print("remote_ssh: --bg cannot be combined with --rsync", file=sys.stderr)
            return 2
        bad_ip = find_raw_ip_violation(rest)
        if bad_ip is not None:
            print(
                f"remote_ssh: refusing hardcoded IPv4 {bad_ip!r} in rsync args; "
                "use canonical mDNS/SSH hostnames (e.g. aarch64-darwin-3.lan)",
                file=sys.stderr,
            )
            return 2
        # Rewrite linux-9 aliases AFTER the raw-IP refusal so the builder's
        # own mapped IPv4 is never mistaken for a hardcoded caller IPv4.
        rewritten: list[str] = []
        linux_involved = False
        for tok in rest:
            new_tok, changed = rewrite_rsync_host_token(tok)
            rewritten.append(new_tok)
            linux_involved = linux_involved or changed
        extra_opts: tuple[str, ...] = ()
        if linux_involved:
            _target, extra_opts = resolve_ssh_host(LINUX_BUILDER_ALIAS)
        ssh_transport = "ssh " + " ".join(
            shlex.quote(x) for x in (*SSH_KEEPALIVE_OPTS, *extra_opts))
        cmd = ["rsync", "-e", ssh_transport, *rewritten]
        return run_bounded_process_group(cmd, timeout_secs)

    host = rest[0]
    remote_cmd = rest[1:]
    if not remote_cmd:
        print(
            "remote_ssh: refusing interactive ssh without a remote command",
            file=sys.stderr,
        )
        return 2
    bad_ip = find_raw_ip_violation([host])
    if bad_ip is not None:
        print(
            f"remote_ssh: refusing hardcoded IPv4 host {bad_ip!r}; "
            "use canonical mDNS/SSH hostnames (e.g. aarch64-darwin-3.lan)",
            file=sys.stderr,
        )
        return 2

    # Alias rewrite AFTER the raw-IP refusal (see rsync path above).
    ssh_target, extra_opts = resolve_ssh_host(host)

    if bg_log is not None:
        payload = [build_remote_bg_script(remote_cmd, bg_log)]
    else:
        payload = remote_cmd

    cmd = ["ssh", "-n", *SSH_KEEPALIVE_OPTS, *extra_opts,
           ssh_target, *payload]
    return run_bounded_process_group(cmd, timeout_secs)


if __name__ == "__main__":
    sys.exit(main())
