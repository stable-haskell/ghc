#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 Phase C/D (w255-12, w257-11): remote Hadrian-free stage1/stage2 offload driver.

Syncs the local checkout to the pinned ``x86_64-linux-9`` builder
(``/build/jvm-ghc-linux9-clean``) via ``scripts/remote_ssh.sh``, runs
``make -f mk/goal0037-stage12.mk stage1 stage2`` (seven-package closure:
the unified driver, four leg/service packages, plus the Phase C2 flag
surface ``unified-ghc-flags`` and the Phase C3 package-db resolver
``unified-ghc-pkgdb``) plus ``--version`` / ``--daemon`` / backend smoke
checks there, and writes one atomic JSON receipt. The driver is a
Hadrian-free refusal guard: it never invokes the legacy builder itself
and fails closed (nonzero exit, diagnostic on stderr, ``fail`` receipt)
when any forbidden build-system mention, any unwired unified package,
or any unpinned host leaks into the offload path.

Standard library only. Local unit checks stay deterministic by
injecting a fake ``run_cmd``; only real runs touch the network.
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

REPO = Path(__file__).resolve().parents[1]
REMOTE_SSH = REPO / "scripts" / "remote_ssh.sh"

CANONICAL_HOST = "x86_64-linux-9"
SHORT_ALIAS = "linux-9"
REMOTE_DIR_DEFAULT = "/build/jvm-ghc-linux9-clean"
STAGE_MAKEFILE = "mk/goal0037-stage12.mk"
LOCAL_STAGE_FILES = ("cabal.project.stage1", "cabal.project.stage2")

# Note [Phase D4 seven-package closure]: every unified package that must
# ride the stage1/stage2 bootstrap fold. Both project files must name all
# of them (checked locally by preflight and remotely by the build shell);
# the makefile additionally builds the flag/pkgdb libraries explicitly
# because the unified-ghc executable does not yet build-depend on them.
UNIFIED_STAGE_PACKAGES = (
    "native-hs/unified-ghc",
    "native-hs/unified-ghc-backend",
    "native-hs/unified-ghc-targets",
    "native-hs/unified-ghc-services",
    "native-hs/unified-ghc-mcp",
    "native-hs/unified-ghc-flags",
    "native-hs/unified-ghc-pkgdb",
)
RECEIPT_SCHEMA = "ghcjvm-goal0037-linux9-stage12-receipt-v1"
RECEIPT_DEFAULT = ".build/goal0037/linux9-stage12-receipt.json"

MAX_REMOTE_TIMEOUT_SECS = 1800
DEFAULT_REMOTE_TIMEOUT_SECS = 1500
DEFAULT_SYNC_TIMEOUT_SECS = 600

RSYNC_EXCLUDES = (".git/", ".build/", "dist-newstyle/")

# Note [Hadrian-free refusal guard]: the forbidden-token pattern below
# is a never-invoke refusal guard, not a build coupling. The only
# acceptable mention of the legacy builder anywhere near this driver is
# the exempt phrase naming the Hadrian-free contract itself.
EXEMPT_PHRASE = "hadrian-free"
FORBIDDEN_BUILD_RE = re.compile(r"hadrian", re.IGNORECASE)

_RAW_IPV4_RE = re.compile(
    r"(?:^|@|HostName=)(\d{1,3}(?:\.\d{1,3}){3})(?:$|:|\s)",
    re.IGNORECASE,
)


class OffloadError(Exception):
    """Fail-closed offload refusal (bad host, dirty text, failed step)."""


def utc_now() -> str:
    """Current UTC time as an ISO-8601 string (receipt timestamps)."""
    return (
        datetime.datetime.now(datetime.timezone.utc)
        .replace(microsecond=0)
        .isoformat()
    )


def refuse_raw_ip(value: str, what: str) -> None:
    """Reject hardcoded IPv4 literals (loopback excepted), fail closed."""
    match = _RAW_IPV4_RE.search(value or "")
    if match and match.group(1) != "127.0.0.1":
        raise OffloadError(
            f"{what} pins hardcoded IPv4 {match.group(1)!r}; "
            f"use the canonical alias {CANONICAL_HOST!r}"
        )


def normalize_host(host: str) -> str:
    """Pin *host* to the canonical Linux-9 builder alias (else refuse)."""
    candidate = (host or "").strip()
    if candidate == SHORT_ALIAS:
        candidate = CANONICAL_HOST
    refuse_raw_ip(candidate, "host")
    if candidate != CANONICAL_HOST:
        raise OffloadError(
            f"unpinned host {host!r}: this driver offloads only to "
            f"{CANONICAL_HOST!r} (alias {SHORT_ALIAS!r})"
        )
    return candidate


def check_remote_dir(remote_dir: str) -> str:
    """Validate the remote checkout dir (absolute, no newlines), fail closed."""
    candidate = (remote_dir or "").strip()
    if not candidate.startswith("/") or "\n" in candidate or "\r" in candidate:
        raise OffloadError(
            f"unpinned remote dir {remote_dir!r}: want an absolute path "
            f"(default {REMOTE_DIR_DEFAULT!r})"
        )
    refuse_raw_ip(candidate, "remote dir")
    return candidate


def find_forbidden_spans(text: str) -> list[str]:
    """Contexts of non-exempt legacy-builder mentions (empty when clean).

    A forbidden-token match is exempt only when its +-8-char window
    names the exempt Hadrian-free contract phrase (same window rule as
    the Phase A gate); every other mention is a fail-closed violation.
    """
    spans: list[str] = []
    lowered = text.lower()
    for match in FORBIDDEN_BUILD_RE.finditer(text):
        window = lowered[max(0, match.start() - 8):match.end() + 8]
        if EXEMPT_PHRASE not in window:
            start = max(0, match.start() - 24)
            spans.append(text[start:match.end() + 24].replace("\n", "\\n"))
    return spans


def assert_text_clean(text: str, what: str) -> None:
    """Refuse *text* carrying a non-exempt legacy-builder mention."""
    spans = find_forbidden_spans(text)
    if spans:
        raise OffloadError(
            f"{what} is not Hadrian-free: {spans[0]!r} "
            f"({len(spans)} violation(s))"
        )


def find_missing_packages(text: str) -> list[str]:
    """Unified packages absent from a stage project file (empty = wired).

    Token-exact: ``native-hs/unified-ghc`` is a string prefix of the leg
    entries, so substring search would pass a file that wires only the
    legs. Only ``packages:`` / leading-comma entries count.
    """
    present: set[str] = set()
    for line in text.splitlines():
        token = line.strip()
        if token.startswith(","):
            token = token[1:].strip()
        elif token.startswith("packages:"):
            token = token[len("packages:"):].strip()
        else:
            continue
        if token:
            present.add(token.split()[0])
    return [pkg for pkg in UNIFIED_STAGE_PACKAGES if pkg not in present]


def build_remote_shell(remote_dir: str) -> str:
    """Remote build + smoke shell (single ssh payload, Hadrian-free)."""
    quoted = shlex.quote(remote_dir)
    wiring_probes = "".join(
        f"grep -q '{pkg}$' cabal.project.stage1 || "
        f'{{ echo "goal0037-stage12: cabal.project.stage1 misses {pkg}"'
        " >&2; exit 1; }\n"
        f"grep -q '{pkg}$' cabal.project.stage2 || "
        f'{{ echo "goal0037-stage12: cabal.project.stage2 misses {pkg}"'
        " >&2; exit 1; }\n"
        for pkg in UNIFIED_STAGE_PACKAGES
    )
    return (
        "set -euo pipefail\n"
        f"cd {quoted}\n"
        + wiring_probes +
        f"make -f {STAGE_MAKEFILE} stage1 stage2\n"
        'STAGE1_BIN=".build/goal0037/stage1/unified-ghc"\n'
        'STAGE2_BIN=".build/goal0037/stage2/unified-ghc"\n'
        'test -x "$STAGE1_BIN"\n'
        'test -x "$STAGE2_BIN"\n'
        '"$STAGE2_BIN" --version\n'
        '"$STAGE2_BIN" --health\n'
        'printf \'version\\nhealth\\npping\\nquit\\n\' | "$STAGE2_BIN" --daemon\n'
        'if command -v ghc >/dev/null 2>&1; then\n'
        '  printf \'main = putStrLn "stage12-ok"\\n\' > /tmp/goal0037-stage12-hello.hs\n'
        '  "$STAGE2_BIN" --make /tmp/goal0037-stage12-hello.hs'
        " -o /tmp/goal0037-stage12-hello\n"
        "  /tmp/goal0037-stage12-hello\n"
        "else\n"
        '  echo "goal0037-stage12: no remote ghc for backend compile smoke" >&2\n'
        "  exit 1\n"
        "fi\n"
    )


def preflight_local(repo_root: Path) -> dict:
    """Gate local stage files (present ones must be clean), never raises."""
    notes: dict = {"checked": [], "skipped": [], "violations": []}
    for name in (*LOCAL_STAGE_FILES, STAGE_MAKEFILE):
        path = repo_root / name
        if not path.is_file():
            notes["skipped"].append(
                f"{name} absent locally (sparse worktree; remote checkout provides it)"
            )
            continue
        try:
            text = path.read_text(encoding="utf-8", errors="replace")
        except OSError as exc:
            notes["violations"].append(f"{name} unreadable: {exc}")
            continue
        spans = find_forbidden_spans(text)
        if spans:
            notes["violations"].append(f"{name}: {spans[0]!r}")
            continue
        if name in LOCAL_STAGE_FILES:
            missing = find_missing_packages(text)
            if missing:
                notes["violations"].append(
                    f"{name} misses unified packages: {', '.join(missing)}"
                )
                continue
        notes["checked"].append(name)
    return notes


def run_cmd(argv: list[str], timeout_s: float) -> subprocess.CompletedProcess:
    """Execute *argv* locally with a hard timeout (mock point for tests)."""
    return subprocess.run(
        argv, capture_output=True, text=True, timeout=timeout_s
    )


def sync_tree(host: str, repo_root: Path, remote_dir: str,
              timeout_s: float) -> subprocess.CompletedProcess:
    """Rsync the checkout to the builder (additive: never --delete)."""
    args: list[str] = ["--rsync", "-az"]
    for pattern in RSYNC_EXCLUDES:
        args += ["--exclude", pattern]
    args += [f"{str(repo_root)}/", f"{host}:{remote_dir}/"]
    return run_cmd(
        [str(REMOTE_SSH), "--timeout", str(int(timeout_s)), *args],
        timeout_s + 30,
    )


def run_remote(host: str, remote_shell: str,
               timeout_s: float) -> subprocess.CompletedProcess:
    """Run the build + smoke shell on the builder via remote_ssh.sh."""
    return run_cmd(
        [str(REMOTE_SSH), "--timeout", str(int(timeout_s)), host, remote_shell],
        timeout_s + 30,
    )


def git_rev(repo_root: Path) -> str:
    """Best-effort HEAD sha (``unknown`` when git is unavailable)."""
    try:
        proc = subprocess.run(
            ["git", "-C", str(repo_root), "rev-parse", "HEAD"],
            capture_output=True, text=True, timeout=30,
        )
        rev = (proc.stdout or "").strip()
        return rev if proc.returncode == 0 and rev else "unknown"
    except (OSError, subprocess.SubprocessError):
        return "unknown"


def write_receipt_atomic(path: Path, payload: dict) -> None:
    """Write *payload* as sorted JSON atomically (tmp + os.replace)."""
    path.parent.mkdir(parents=True, exist_ok=True)
    text = json.dumps(payload, indent=2, sort_keys=True) + "\n"
    fd, tmp_name = tempfile.mkstemp(
        dir=str(path.parent), prefix=path.name + ".", suffix=".tmp"
    )
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as handle:
            handle.write(text)
            handle.flush()
            os.fsync(handle.fileno())
        os.replace(tmp_name, path)
    except BaseException:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise


def tail_text(blob: str | None, limit: int = 4000) -> str:
    """Last *limit* chars of *blob* (receipts stay bounded)."""
    return (blob or "")[-limit:]


def parse_args(argv: list[str] | None = None) -> argparse.Namespace:
    """Driver CLI (thin: stratification is host x commit, fail fast)."""
    parser = argparse.ArgumentParser(
        description=(
            "Offload the Hadrian-free stage1/stage2 build and smoke "
            f"checks to {CANONICAL_HOST} and write an atomic JSON receipt."
        ),
        epilog=(
            "Remote command: unified-package wiring probes for all seven "
            "stage packages, then make -f mk/goal0037-stage12.mk stage1 "
            "stage2 plus stage2 --version / --health / --daemon and a "
            "backend compile smoke; sync is additive rsync (never --delete)."
        ),
    )
    parser.add_argument("--host", default=CANONICAL_HOST,
                        help=f"builder alias (pinned to {CANONICAL_HOST!r})")
    parser.add_argument("--remote-dir", default=REMOTE_DIR_DEFAULT,
                        help="remote checkout dir "
                             f"(default {REMOTE_DIR_DEFAULT!r})")
    parser.add_argument("--out", default=RECEIPT_DEFAULT,
                        help="receipt path, repo-relative or absolute "
                             f"(default {RECEIPT_DEFAULT!r})")
    parser.add_argument("--timeout", type=float,
                        default=DEFAULT_REMOTE_TIMEOUT_SECS,
                        help="remote command bound in seconds "
                             f"(default {DEFAULT_REMOTE_TIMEOUT_SECS:g}, "
                             f"max {MAX_REMOTE_TIMEOUT_SECS})")
    parser.add_argument("--sync-timeout", type=float,
                        default=DEFAULT_SYNC_TIMEOUT_SECS,
                        help="rsync bound in seconds "
                             f"(default {DEFAULT_SYNC_TIMEOUT_SECS:g})")
    parser.add_argument("--skip-sync", action="store_true",
                        help="reuse the remote checkout without re-syncing")
    parser.add_argument("--check-only", action="store_true",
                        help="run local gates only (no network, no receipt)")
    return parser.parse_args(argv)


def execute(args: argparse.Namespace) -> int:
    """Run the offload; always returns an exit code (never raises)."""
    started = utc_now()
    receipt: dict = {
        "schema": RECEIPT_SCHEMA,
        "driver": "scripts/run_goal0037_linux9_stage12.py",
        "host": args.host,
        "remote_dir": args.remote_dir,
        "git_rev": git_rev(REPO),
        "started_at": started,
        "status": "fail",
    }
    try:
        host = normalize_host(args.host)
        remote_dir = check_remote_dir(args.remote_dir)
        if not 0 < args.timeout <= MAX_REMOTE_TIMEOUT_SECS:
            raise OffloadError(
                f"--timeout must be in (0, {MAX_REMOTE_TIMEOUT_SECS}] "
                f"(got {args.timeout})"
            )
        if not 0 < args.sync_timeout <= MAX_REMOTE_TIMEOUT_SECS:
            raise OffloadError(
                f"--sync-timeout must be in (0, {MAX_REMOTE_TIMEOUT_SECS}] "
                f"(got {args.sync_timeout})"
            )
        receipt["host"] = host
        receipt["remote_dir"] = remote_dir

        notes = preflight_local(REPO)
        receipt["local_preflight"] = notes
        if notes["violations"]:
            raise OffloadError(
                "local preflight violations: " + "; ".join(notes["violations"])
            )

        remote_shell = build_remote_shell(remote_dir)
        assert_text_clean(remote_shell, "remote build shell")

        if args.check_only:
            print(
                f"check-only: ok host={host} remote_dir={remote_dir} "
                f"checked={len(notes['checked'])} "
                f"skipped={len(notes['skipped'])}",
                flush=True,
            )
            return 0

        if not args.skip_sync:
            sync_proc = sync_tree(host, REPO, remote_dir, args.sync_timeout)
            receipt["sync"] = {
                "returncode": sync_proc.returncode,
                "stdout_tail": tail_text(sync_proc.stdout),
                "stderr_tail": tail_text(sync_proc.stderr),
            }
            if sync_proc.returncode != 0:
                raise OffloadError(
                    "rsync to "
                    f"{host}:{remote_dir} failed "
                    f"(exit {sync_proc.returncode}): "
                    + tail_text(sync_proc.stderr, 500)
                )
        else:
            receipt["sync"] = {"skipped": True}

        remote_proc = run_remote(host, remote_shell, args.timeout)
        receipt["remote_build"] = {
            "returncode": remote_proc.returncode,
            "stdout_tail": tail_text(remote_proc.stdout),
            "stderr_tail": tail_text(remote_proc.stderr),
        }
        if remote_proc.returncode != 0:
            raise OffloadError(
                f"remote stage1/stage2 build+smoke failed "
                f"(exit {remote_proc.returncode}): "
                + tail_text(remote_proc.stderr, 500)
            )

        receipt["status"] = "pass"
        receipt["ended_at"] = utc_now()
        out_path = Path(args.out)
        if not out_path.is_absolute():
            out_path = REPO / out_path
        write_receipt_atomic(out_path, receipt)
        print(f"offload: pass receipt={out_path}", flush=True)
        return 0
    except Exception as exc:  # fail closed: unexpected errors also refuse
        receipt["ended_at"] = utc_now()
        receipt["error"] = f"{type(exc).__name__}: {exc}"
        try:
            out_path = Path(args.out)
            if not out_path.is_absolute():
                out_path = REPO / out_path
            if not args.check_only:
                write_receipt_atomic(out_path, receipt)
        except OSError as write_exc:
            print(f"offload: fail ({exc}); receipt unwritable: {write_exc}",
                  file=sys.stderr, flush=True)
            return 1
        print(f"offload: fail ({exc})", file=sys.stderr, flush=True)
        return 1


def main(argv: list[str] | None = None) -> int:
    """CLI entry point (returns the process exit code)."""
    try:
        return execute(parse_args(argv))
    except SystemExit as exc:
        code = exc.code
        return code if isinstance(code, int) else 2


if __name__ == "__main__":
    sys.exit(main())
