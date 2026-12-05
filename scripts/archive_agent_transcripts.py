#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Archive sanitized jvm-ghc development chat transcripts to Google Drive.

Scans host agent session stores (claude, codex, gemini, muse, grok, opencode)
in read-only mode, admits strictly jvm-ghc-scoped sessions, streams each
through secret redaction, and writes compressed blobs (zstd primary, bz2
fallback) under Google Drive
``My Drive/jvm-ghc-agent-logs/`` with an incremental sync ledger.

The Git repository stays free of log blobs: only code, docs, and a
lightweight JSON receipt (``docs/reports/agent-logs-gdrive-receipt.json``)
are committed.

Usage:
    python3 scripts/archive_agent_transcripts.py [--jobs N]
        [--compression zst|bz2] [--max-part-bytes N]
        [--out-dir DIR] [--receipt PATH | --no-receipt]
"""
from __future__ import annotations

import argparse
import bz2
import concurrent.futures
import glob
import hashlib
import json
import os
import re
import shutil
import sqlite3
import subprocess
import sys
import tarfile
import tempfile
import urllib.parse
from datetime import datetime, timezone
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

HOME = Path.home()
DEFAULT_GDRIVE_MOUNT = (
    HOME / "Library" / "CloudStorage" / "GoogleDrive-moritz.angermann@gmail.com"
    / "My Drive"
)
DEFAULT_OUT_DIR = DEFAULT_GDRIVE_MOUNT / "jvm-ghc-agent-logs"
DEFAULT_STAGE_DIR = HOME / ".cache" / "ghc-jvm" / "agent-logs-stage"
MAX_SHARD_TAR_BYTES = 250 * 1024 * 1024
#: Backwards-compatible alias: the legacy in-repo ``agent.logs/`` location.
#: New runs default to Google Drive; nothing is ever written here unless
#: explicitly passed via ``--out-dir``.
OUT_DIR = DEFAULT_OUT_DIR
GDRIVE_ACCOUNT = "moritz.angermann@gmail.com"
GDRIVE_FOLDER = "My Drive/jvm-ghc-agent-logs"
DEFAULT_RECEIPT = ROOT / "docs" / "reports" / "agent-logs-gdrive-receipt.json"

JVMGHC_ROOT = "/Users/angerman/Projects/zw3rk/jvm-ghc"

CLAUDE_DIR = Path(os.environ.get("CLAUDE_DIR", str(HOME / ".claude" / "projects")))
CODEX_HOME = Path(os.environ.get("CODEX_HOME", str(HOME / ".codex")))
MUSE_HOME = Path(os.environ.get("MUSE_HOME", str(HOME / ".local" / "share" / "muse")))
GROK_HOME = Path(os.environ.get("GROK_HOME", str(HOME / ".grok")))
GEMINI_BRAIN = Path(
    os.environ.get("GEMINI_BRAIN", str(HOME / ".gemini" / "antigravity-cli" / "brain"))
)
OPENCODE_DB = Path(
    os.environ.get(
        "OPENCODE_DB", str(HOME / ".local" / "share" / "opencode" / "opencode.db")
    )
)

MAX_RAW_PART_BYTES = 200 * 1024 * 1024
CHUNK_BYTES = 1024 * 1024

ZSTD_ARGS_SMALL = ["-3", "-q"]
ZSTD_ARGS_LARGE = ["-6", "--long=27", "-T2", "-q"]
ZSTD_LARGE_THRESHOLD = 8 * 1024 * 1024

SAFE_RE = re.compile(r"[^A-Za-z0-9._-]+")


def safe_name(s: str, limit: int = 120) -> str:
    """Make a filesystem-safe token from a session id."""
    s = SAFE_RE.sub("_", s).strip("._-") or "session"
    return s[:limit]


def is_jvmghc_path(p: str | None) -> bool:
    """Fail-closed jvm-ghc workspace check."""
    if not p:
        return False
    p = os.path.expanduser(p)
    if p == JVMGHC_ROOT:
        return True
    if p.startswith(JVMGHC_ROOT + "/"):
        return True
    if p.startswith(JVMGHC_ROOT + "-wt-"):
        return True
    if p.startswith("/private/tmp/jvm-ghc"):
        return True
    return False


# ---------------------------------------------------------------------------
# Secret redaction
# ---------------------------------------------------------------------------

REDACTED = "<REDACTED_SECRET>"
REDACTED_KEY = "<REDACTED_PRIVATE_KEY>"

_PATTERNS_HINTED: list[tuple[tuple[str, ...], re.Pattern, str]] = [
    (("sk-ant-",), re.compile(r"sk-ant-[A-Za-z0-9_-]{16,}"), REDACTED),
    (("github_pat_",), re.compile(r"github_pat_[A-Za-z0-9_]{16,}"), REDACTED),
    (("ghp_", "gho_", "ghu_", "ghs_", "ghr_"), re.compile(r"gh[pousr]_[A-Za-z0-9]{16,}"), REDACTED),
    (("glpat-",), re.compile(r"glpat-[A-Za-z0-9_-]{16,}"), REDACTED),
    (("xai-",), re.compile(r"xai-[A-Za-z0-9_-]{16,}"), REDACTED),
    (("sk-",), re.compile(r"sk-(?:proj-|live-|test-)?[A-Za-z0-9_-]{20,}"), REDACTED),
    (("AIza",), re.compile(r"AIza[0-9A-Za-z_-]{30,}"), REDACTED),
    (("ya29.",), re.compile(r"ya29\.[0-9A-Za-z_-]{20,}"), REDACTED),
    (("AKIA",), re.compile(r"\bAKIA[0-9A-Z]{16}\b"), REDACTED),
    (("xoxb-", "xoxa-", "xoxp-", "xoxr-", "xoxs-"), re.compile(r"xox[baprs]-[0-9A-Za-z-]{16,}"), REDACTED),
    (
        ("auth", "Auth", "AUTH"),
        re.compile(
            r"(?i)(authorization\s*[:=]\s*(?:bearer|basic|token)\s+)"
            r"[A-Za-z0-9._~+/=-]{12,}"
        ),
        r"\1" + REDACTED,
    ),
    (
        ("API_KEY", "AUTH_TOKEN", "ACCESS_TOKEN", "SECRET_KEY", "CLIENT_SECRET", "REFRESH_TOKEN", "PRIVATE_KEY", "PASSWORD"),
        re.compile(
            r"\b((?:[A-Z0-9]+_)*(?:API_KEY|AUTH_TOKEN|ACCESS_TOKEN|SECRET_KEY|"
            r"CLIENT_SECRET|REFRESH_TOKEN|PRIVATE_KEY|PASSWORD))\s*=\s*"
            r"([^\s\"'`\\]{8,})"
        ),
        r"\1=" + REDACTED,
    ),
    (
        ("key\"", "token\"", "secret\""),
        re.compile(
            r"(\"(?:api[_-]?key|access[_-]?token|refresh[_-]?token|"
            r"id[_-]?token|client[_-]?secret|private[_-]?key|"
            r"auth[_-]?token)\"\s*:\s*\")([^\"]{8,})(\")"
        ),
        r"\1" + REDACTED + r"\3",
    ),
    (
        ("PRIVATE KEY-----",),
        re.compile(
            r"-----BEGIN [A-Z0-9 ]*PRIVATE KEY-----.*?-----END [A-Z0-9 ]*PRIVATE KEY-----",
            re.DOTALL,
        ),
        REDACTED_KEY,
    ),
    (
        ("PRIVATE KEY-----",),
        re.compile(r"-----BEGIN (?:RSA |OPENSSH |EC )?PRIVATE KEY-----"),
        REDACTED_KEY,
    ),
]
_PATTERNS = [(rx, repl) for _, rx, repl in _PATTERNS_HINTED]

_PEM_BEGIN_RE = re.compile(r"-----BEGIN [A-Z0-9 ]*PRIVATE KEY-----")
_PEM_END_RE = re.compile(r"-----END [A-Z0-9 ]*PRIVATE KEY-----")

_VERIFY_LEAK_RE = re.compile(
    r"gh[pousr]_[A-Za-z0-9]{16,}|"
    r"github_pat_[A-Za-z0-9_]{16,}|"
    r"sk-ant-[A-Za-z0-9_-]{16,}|"
    r"xai-[A-Za-z0-9_-]{16,}|"
    r"AIza[0-9A-Za-z_-]{30,}|"
    r"\bAKIA[0-9A-Z]{16}\b|"
    r"-----BEGIN (?:RSA |OPENSSH |EC )?PRIVATE KEY-----"
)


_FAST_SECRET_HINT_BYTES_RE = re.compile(
    rb"sk-|gh[pousr]_|github_pat_|glpat-|xai-|AIza|ya29\.|AKIA|xox[baprs]-|"
    rb"PRIVATE KEY|[Aa]uthorization|"
    rb"API_KEY|AUTH_TOKEN|ACCESS_TOKEN|SECRET_KEY|CLIENT_SECRET|"
    rb"REFRESH_TOKEN|PRIVATE_KEY|PASSWORD|"
    rb"api[_-]?key|access[_-]?token|refresh[_-]?token|id[_-]?token|"
    rb"client[_-]?secret|private[_-]?key|auth[_-]?token"
)


_FAST_SECRET_HINT_RE = re.compile(
    r"sk-|gh[pousr]_|github_pat_|glpat-|xai-|AIza|ya29\.|AKIA|xox[baprs]-|"
    r"PRIVATE KEY|[Aa]uthorization|"
    r"API_KEY|AUTH_TOKEN|ACCESS_TOKEN|SECRET_KEY|CLIENT_SECRET|"
    r"REFRESH_TOKEN|PRIVATE_KEY|PASSWORD|"
    r"api[_-]?key|access[_-]?token|refresh[_-]?token|id[_-]?token|"
    r"client[_-]?secret|private[_-]?key|auth[_-]?token"
)


def redact_secrets(line: str) -> tuple[str, int]:
    """Redact secrets in one text line. Returns (redacted, count)."""
    if not _FAST_SECRET_HINT_RE.search(line):
        return line, 0
    total = 0
    for hints, rx, repl in _PATTERNS_HINTED:
        if any(h in line for h in hints):
            line, n = rx.subn(repl, line)
            total += n
    return line, total


def verify_no_unredacted_secrets(redacted_line: str) -> None:
    """Fail closed if a high-confidence raw secret token survived."""
    if not _FAST_SECRET_HINT_RE.search(redacted_line):
        return
    m = _VERIFY_LEAK_RE.search(redacted_line)
    if m:
        raise RuntimeError(
            f"unredacted secret marker {m.group(0)[:12]!r} survived redaction; "
            "refusing to write output"
        )


# ---------------------------------------------------------------------------
# Compression helpers
# ---------------------------------------------------------------------------

def find_zstd() -> str | None:
    """Locate a zstd binary: PATH first, then newest nix store copy."""
    found = shutil.which("zstd")
    if found:
        return found
    cands = sorted(glob.glob("/nix/store/*-zstd-*/bin/zstd"))
    if cands:
        return cands[-1]
    return None


class _Writer:
    def write(self, data: bytes) -> None: ...  # pragma: no cover
    def close(self) -> None: ...  # pragma: no cover


class _ZstdWriter(_Writer):
    def __init__(self, tmp_path: Path, zstd_bin: str,
                 source_hint_bytes: int = 0) -> None:
        self._fh = open(tmp_path, "wb")
        zargs = (ZSTD_ARGS_LARGE if source_hint_bytes >= ZSTD_LARGE_THRESHOLD
                 else ZSTD_ARGS_SMALL)
        self._proc = subprocess.Popen(
            [zstd_bin, *zargs, "-c"],
            stdin=subprocess.PIPE,
            stdout=self._fh,
        )

    def write(self, data: bytes) -> None:
        assert self._proc.stdin is not None
        self._proc.stdin.write(data)

    def close(self) -> None:
        assert self._proc.stdin is not None
        self._proc.stdin.close()
        rc = self._proc.wait()
        self._fh.close()
        if rc != 0:
            raise RuntimeError(f"zstd compression failed (rc={rc})")


class _Bz2Writer(_Writer):
    def __init__(self, tmp_path: Path) -> None:
        self._fh = open(tmp_path, "wb")
        self._comp = bz2.BZ2Compressor(9)

    def write(self, data: bytes) -> None:
        chunk = self._comp.compress(data)
        if chunk:
            self._fh.write(chunk)

    def close(self) -> None:
        tail = self._comp.flush()
        if tail:
            self._fh.write(tail)
        self._fh.close()


def open_compressor(tmp_path: Path, compression: str, zstd_bin: str | None,
                    source_hint_bytes: int = 0) -> _Writer:
    if compression == "zst":
        if not zstd_bin:
            raise RuntimeError("zst compression requested but no zstd binary found")
        return _ZstdWriter(tmp_path, zstd_bin, source_hint_bytes)
    return _Bz2Writer(tmp_path)


def decompress_bytes(path: Path) -> bytes:
    """Decompress one blob (used by tests and the manifest reader)."""
    if path.suffix == ".zst":
        zstd_bin = find_zstd()
        if not zstd_bin:
            raise RuntimeError("cannot decompress .zst without a zstd binary")
        proc = subprocess.run(
            [zstd_bin, "-d", "-c", str(path)],
            capture_output=True,
        )
        if proc.returncode != 0:
            raise RuntimeError(f"zstd -d failed for {path}")
        return proc.stdout
    if path.suffix == ".bz2":
        with open(path, "rb") as fh:
            return bz2.decompress(fh.read())
    raise RuntimeError(f"unknown compressed suffix: {path}")


# ---------------------------------------------------------------------------
# Session discovery (all stores opened read-only; credential files ignored)
# ---------------------------------------------------------------------------

class Session(tuple):  # provider, session_id, source, workspace, model, title
    __slots__ = ()
    provider: str
    session_id: str
    source: Path
    workspace: str
    model: str
    title: str

    def __new__(cls, provider, session_id, source, workspace="", model="", title=""):
        return tuple.__new__(
            cls, (provider, session_id, source, workspace, model, title)
        )

    def __reduce__(self):
        return (Session, tuple(self))

    @property
    def provider(self): return self[0]
    @property
    def session_id(self): return self[1]
    @property
    def source(self): return self[2]
    @property
    def workspace(self): return self[3]
    @property
    def model(self): return self[4]
    @property
    def title(self): return self[5]


def _month_of(ts_ns: int) -> str:
    return datetime.fromtimestamp(ts_ns / 1e9, tz=timezone.utc).strftime("%Y-%m")


def _claude_workspace(dname: str) -> str:
    prefix = "-Users-angerman-Projects-zw3rk-jvm-ghc"
    rest = dname[len(prefix):] if dname.startswith(prefix) else ""
    return JVMGHC_ROOT + rest


def discover_claude() -> list[Session]:
    """Claude file sessions under ~/.claude/projects/."""
    out: list[Session] = []
    if not CLAUDE_DIR.is_dir():
        return out
    prefix = "-Users-angerman-Projects-zw3rk-jvm-ghc"
    for proj in sorted(CLAUDE_DIR.iterdir()):
        if not proj.is_dir():
            continue
        name = proj.name
        if name in ("auth.json", ".claude.json"):
            continue
        # Fail closed: only the exact root encoding or a "-..." suffix
        # of it (worktree variants) may pass; the workspace check below
        # admits only genuine jvm-ghc paths.
        if not (name == prefix or name.startswith(prefix + "-")):
            continue
        workspace = _claude_workspace(name)
        if not is_jvmghc_path(workspace):
            continue
        for path in sorted(proj.rglob("*.jsonl")):
            if path.name in ("auth.json", ".claude.json"):
                continue
            rel = path.relative_to(proj).as_posix()
            sid = safe_name(f"{name}--{rel[:-6]}")
            out.append(Session("claude", sid, path, workspace))
    return out


def _query_sqlite_ro(db: Path, sql: str) -> list[tuple]:
    if not db.is_file():
        return []
    uri = f"file:{db}?mode=ro&immutable=1"
    try:
        con = sqlite3.connect(uri, uri=True, timeout=5)
    except sqlite3.Error:
        try:
            con = sqlite3.connect(f"file:{db}?mode=ro", uri=True, timeout=5)
        except sqlite3.Error:
            return []
    try:
        return con.execute(sql).fetchall()
    except sqlite3.Error:
        return []
    finally:
        con.close()


def discover_codex() -> list[Session]:
    """Codex threads from state_5.sqlite plus unindexed rollout jsonl files."""
    out: list[Session] = []
    seen: set[str] = set()
    db = CODEX_HOME / "state_5.sqlite"
    rows = _query_sqlite_ro(
        db, "SELECT id, cwd, rollout_path, created_at, updated_at, title,"
        " model_provider FROM threads"
        if _sqlite_has_table(db, "threads") else "SELECT 1 WHERE 0",
    )
    for row in rows:
        try:
            tid, cwd, rollout, _c, _u, title, provider = row[:7]
        except (ValueError, TypeError):
            continue
        if not is_jvmghc_path(str(cwd or "")):
            continue
        src = Path(str(rollout)) if rollout else None
        if src is None or not src.is_file():
            continue
        try:
            key = str(src.resolve())
        except OSError:
            continue
        if key in seen:
            continue
        seen.add(key)
        out.append(Session("codex", safe_name(f"codex-{tid}"), src,
                           str(cwd), str(provider or ""), str(title or "")))
    sess_dir = CODEX_HOME / "sessions"
    if sess_dir.is_dir() and len(rows) <= 10:
        for path in sorted(sess_dir.rglob("*.jsonl")):
            try:
                key = str(path.resolve())
            except OSError:
                continue
            if key in seen:
                continue
            cwd = _codex_rollout_cwd(path)
            if cwd is None or not is_jvmghc_path(cwd):
                continue
            seen.add(key)
            out.append(Session("codex", safe_name(f"rollout-{path.stem}"),
                               path, cwd))
    return out


def _sqlite_has_table(db: Path, table: str) -> bool:
    try:
        rows = _query_sqlite_ro(
            db, f"SELECT name FROM sqlite_master WHERE type='table'"
            f" AND name='{table}'")
        return bool(rows)
    except Exception:
        return False


def _codex_rollout_cwd(path: Path) -> str | None:
    try:
        with open(path, "rb") as fh:
            head = fh.read(65536)
        line = head.split(b"\n", 1)[0].decode("utf-8", errors="replace")
        if '"session_meta"' not in line and '"cwd"' not in line:
            return None
        try:
            rec = json.loads(line)
        except json.JSONDecodeError:
            return None
        payload = rec.get("payload", rec) if isinstance(rec, dict) else {}
        cwd = payload.get("cwd") if isinstance(payload, dict) else None
        return str(cwd) if cwd else None
    except OSError:
        return None


def discover_muse() -> list[Session]:
    """Muse sessions from session-index.db plus unindexed session logs."""
    out: list[Session] = []
    seen: set[str] = set()
    db = MUSE_HOME / "session-index.db"
    if _sqlite_has_table(db, "sessions"):
        rows = _query_sqlite_ro(
            db, "SELECT session_id, workspace_root, session_log_path,"
            " provider_id, model_id, git_branch, title, created_at_us,"
            " updated_at_us FROM sessions")
        for row in rows:
            try:
                (sid, ws, log_path, provider, model, _branch, title,
                 _c, _u) = row[:9]
            except (ValueError, TypeError):
                continue
            ws = str(ws or "")
            if not is_jvmghc_path(ws):
                if ws.startswith("/private/tmp/wo-") or ws.startswith(
                        "/private/tmp/wt-"):
                    if not _muse_log_confirms_jvmghc(log_path):
                        continue
                else:
                    continue
            src = Path(str(log_path)) if log_path else None
            if src is None or not src.is_file():
                continue
            try:
                key = str(src.resolve())
            except OSError:
                continue
            if key in seen:
                continue
            seen.add(key)
            out.append(Session("muse", safe_name(f"muse-{sid}"), src, ws,
                               str(model or provider or ""),
                               str(title or "")))
    sess_root = MUSE_HOME / "sessions"
    if sess_root.is_dir() and len(out) <= 10:
        for child in sorted(sess_root.iterdir()):
            if child.name.startswith("."):
                # Skip .msp-view-v1 (13k+ internal view dirs already indexed
                # in session-index.db above).
                continue
            cands = (sorted(child.rglob("*.jsonl")) if child.is_dir()
                     else ([child] if child.suffix == ".jsonl" else []))
            for path in cands:
                try:
                    key = str(path.resolve())
                except OSError:
                    continue
                if key in seen:
                    continue
                ws = _muse_log_workspace(path)
                if ws is None or not is_jvmghc_path(ws):
                    continue
                seen.add(key)
                out.append(Session("muse", safe_name(f"log-{path.stem}"),
                                   path, ws))
    return out


def _muse_log_confirms_jvmghc(log_path: str | None) -> bool:
    if not log_path:
        return False
    try:
        with open(log_path, "rb") as fh:
            head = fh.read(65536).decode("utf-8", errors="replace")
        return JVMGHC_ROOT in head
    except OSError:
        return False


def _muse_log_workspace(path: Path) -> str | None:
    try:
        with open(path, "rb") as fh:
            head = fh.read(65536).decode("utf-8", errors="replace")
        if JVMGHC_ROOT not in head:
            return None
        for line in head.splitlines()[:20]:
            try:
                rec = json.loads(line)
            except json.JSONDecodeError:
                continue
            if isinstance(rec, dict):
                for k in ("workspace_root", "workspace", "cwd"):
                    if isinstance(rec.get(k), str) and is_jvmghc_path(rec[k]):
                        return rec[k]
        return JVMGHC_ROOT
    except OSError:
        return None


def discover_grok() -> list[Session]:
    """Grok sessions: URL-decoded directory names must be jvm-ghc scoped."""
    out: list[Session] = []
    sess = GROK_HOME / "sessions"
    if not sess.is_dir():
        return out
    for entry in sorted(sess.iterdir()):
        if not entry.is_dir():
            continue
        decoded = urllib.parse.unquote(entry.name)
        if not is_jvmghc_path(decoded):
            continue
        files: list[Path] = sorted(
            [p for p in entry.rglob("*")
             if p.is_file() and p.suffix in (".jsonl", ".json")]
        )
        ws_h = hashlib.sha256(entry.name.encode("utf-8")).hexdigest()[:8]
        for path in files:
            if path.name in ("auth.json", ".claude.json"):
                continue
            if path.parent == entry:
                sid = safe_name(f"grok-{entry.name}--{path.stem}")
            else:
                rel = path.relative_to(entry).with_suffix("").as_posix()
                sid = safe_name(f"grok-{ws_h}--{rel}")
            out.append(Session("grok", sid, path, decoded))
    return out


_OTHER_ROOTS = (
    "/Users/angerman/Projects/zw3rk/redeye",
    "/Users/angerman/Projects/zw3rk/cabol",
    "/Users/angerman/Projects/iohk/bean",
    "/Users/angerman/Projects/zw3rk/birc",
    "/Users/angerman/Projects/stable-haskell-ghc",
)

# Note [Single-pass workspace scan]: compiled once at import so the
# per-session admission checks stay O(N) in the header size instead of
# recompiling (or rescanning for every foreign root) on each session.
_GEMINI_WORKSPACE_RE = re.compile(
    r"Active Workspaces:(.*?)(?:\n\s*\n|\Z)", re.DOTALL
)
_GEMINI_CWD_RE = re.compile(r"Command Working Directory:\s*(\S+)")
_UUID_RE = re.compile(
    r"[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-"
    r"[0-9a-fA-F]{4}-[0-9a-fA-F]{12}"
)
_CONVERSATION_RE = re.compile(r"conversation://([0-9a-fA-F-]{36})")
_CONVERSATION_ID_RE = re.compile(
    r'"conversationId"\s*:\s*"([0-9a-fA-F-]{36})"'
)


def _gemini_head_admits(head: str) -> bool:
    # See Note [Single-pass workspace scan]: one header scan per check,
    # foreign roots tested in a single short-circuit pass.
    if JVMGHC_ROOT not in head:
        return False
    m = _GEMINI_WORKSPACE_RE.search(head)
    if m:
        block = m.group(1)
        if JVMGHC_ROOT in block:
            return True
        # Active-workspace list names a workspace set without jvm-ghc:
        # fail closed against other projects.
        if any(other in block for other in _OTHER_ROOTS):
            return False
        m2 = _GEMINI_CWD_RE.search(head)
        if m2 and is_jvmghc_path(m2.group(1)):
            return True
        return False
    head_prefix = head[:65536]
    if head.count(JVMGHC_ROOT) == 0 and any(
        other in head_prefix for other in _OTHER_ROOTS
    ):
        return False
    # Headless agy --print runs: step-0 USER_REQUEST names the jvm-ghc path
    # and zero other project roots.
    if "USER_REQUEST" in head:
        if any(o in head for o in _OTHER_ROOTS):
            return False
        return True
    return True


def discover_gemini() -> list[Session]:
    """Gemini brain transcripts plus child subagent closure."""
    out: list[Session] = []
    if not GEMINI_BRAIN.is_dir():
        return out
    by_uuid: dict[str, Path] = {}
    admitted: dict[str, Path] = {}
    for brain in sorted(GEMINI_BRAIN.iterdir()):
        logs = brain / ".system_generated" / "logs"
        if not logs.is_dir():
            continue
        for t in sorted(logs.iterdir()):
            if t.is_dir():
                continue
            if t.name not in ("transcript_full.jsonl", "transcript.jsonl"):
                continue
            uid = brain.name
            # Prefer transcript_full.jsonl over transcript.jsonl.
            if uid in by_uuid and t.name == "transcript.jsonl":
                continue
            if uid in by_uuid and by_uuid[uid].name == "transcript_full.jsonl":
                continue
            by_uuid[uid] = t
    for uid, t in sorted(by_uuid.items()):
        try:
            with open(t, "rb") as fh:
                head = fh.read(65536).decode("utf-8", errors="replace")
        except OSError:
            continue
        if _gemini_head_admits(head):
            admitted[uid] = t
    child_ids: set[str] = set()
    uuid_re = _UUID_RE  # documented shape of child ids
    for uid, t in admitted.items():
        try:
            with open(t, "rb") as fh:
                blob = fh.read(8 * 1024 * 1024).decode("utf-8", errors="replace")
        except OSError:
            continue
        # See Note [Single-pass workspace scan]: precompiled passes.
        child_ids.update(m.group(1) for m in _CONVERSATION_RE.finditer(blob))
        child_ids.update(m.group(1) for m in _CONVERSATION_ID_RE.finditer(blob))
        _ = uuid_re  # documented shape of child ids
    for uid, t in sorted(by_uuid.items()):
        if uid in admitted or uid in child_ids:
            out.append(Session("gemini", safe_name(f"gemini-{uid}"), t,
                               JVMGHC_ROOT))
    return out


def discover_opencode() -> list[Session]:
    """Opencode sessions exported to synthetic jsonl (0 rows today)."""
    out: list[Session] = []
    if not OPENCODE_DB.is_file():
        return out
    if not (_sqlite_has_table(OPENCODE_DB, "session")
            and _sqlite_has_table(OPENCODE_DB, "message")
            and _sqlite_has_table(OPENCODE_DB, "part")):
        return out
    try:
        rows = _query_sqlite_ro(
            OPENCODE_DB, "SELECT id, directory, title FROM session")
    except Exception:
        return []
    matches = [r for r in rows
               if len(r) >= 2 and is_jvmghc_path(str(r[1] or ""))]
    if not matches:
        return out
    # Synthetic jsonl exports live in the OS temp dir, never in the archive
    # output (which may be a CloudStorage mount): opencode rows are small.
    tmpdir = Path(tempfile.mkdtemp(prefix="opencode-export-"))
    for r in matches:
        sid = str(r[0])
        workspace = str(r[1])
        title = str(r[2]) if len(r) > 2 else ""
        synth = tmpdir / f"opencode-{safe_name(sid)}.jsonl"
        try:
            msgs = _query_sqlite_ro(
                OPENCODE_DB,
                f"SELECT id, role, content FROM message WHERE session_id='{sid}'"
                if _sqlite_has_column(OPENCODE_DB, "message", "session_id")
                else "SELECT 1 WHERE 0",
            )
            with open(synth, "w", encoding="utf-8") as fh:
                for m in msgs:
                    fh.write(json.dumps({"session_id": sid, "message": list(m)},
                                        ensure_ascii=False) + "\n")
        except OSError:
            continue
        out.append(Session("opencode", safe_name(f"opencode-{sid}"), synth,
                           workspace, "", title))
    return out


def _sqlite_has_column(db: Path, table: str, column: str) -> bool:
    try:
        rows = _query_sqlite_ro(db, f"PRAGMA table_info({table})")
        return any(len(r) > 1 and r[1] == column for r in rows)
    except Exception:
        return False


# ---------------------------------------------------------------------------
# Streaming sanitize + compress with bounded chunking
# ---------------------------------------------------------------------------

def _publish_blob(local_tmp: Path, dest_dir: Path, final_name: str) -> Path:
    """Copy a finished local blob onto the target filesystem atomically.

    Compressors stream into a local ``/tmp`` file so cross-filesystem runs
    (``/tmp`` -> CloudStorage) never hit ``EXDEV`` and the Drive FileProvider
    sees one complete upload per file instead of thousands of small writes.
    """
    dest_dir.mkdir(parents=True, exist_ok=True)
    staging = dest_dir / (final_name + ".tmp")
    try:
        shutil.copyfile(str(local_tmp), str(staging))
        os.replace(staging, dest_dir / final_name)
    finally:
        try:
            local_tmp.unlink()
        except OSError:
            pass
    return dest_dir / final_name


def _new_local_tmp() -> Path:
    fd, name = tempfile.mkstemp(prefix="agent-logs-", suffix=".part")
    os.close(fd)
    return Path(name)


def process_session(sess: Session, out_root: Path, compression: str,
                    zstd_bin: str | None,
                    max_part_bytes: int = MAX_RAW_PART_BYTES) -> dict:
    """Sanitize + compress one session. Returns the manifest record."""
    provider, sid = sess.provider, sess.session_id
    st = sess.source.stat()
    month = _month_of(st.st_mtime_ns)
    dest_dir = out_root / provider / month
    dest_dir.mkdir(parents=True, exist_ok=True)
    ext = ".jsonl.zst" if compression == "zst" else ".jsonl.bz2"
    base = f"{sid}{ext}"

    digest = hashlib.sha256()
    redactions = 0
    raw_bytes = 0
    comp_bytes = 0
    part_index = 1
    part_raw = 0
    writer: _Writer | None = None

    def _part_name(idx: int) -> str:
        return base if idx == 1 else f"{sid}.part{idx:03d}{ext}"

    try:
        hint_sz = sess.source.stat().st_size
    except OSError:
        hint_sz = 0
    local_tmp = _new_local_tmp()
    writer = open_compressor(local_tmp, compression, zstd_bin, hint_sz)
    final_names: list[str] = []

    def _flush_part() -> None:
        nonlocal comp_bytes, local_tmp, writer
        assert writer is not None
        writer.close()
        final = _publish_blob(local_tmp, dest_dir, _part_name(part_index))
        comp_bytes += final.stat().st_size
        final_names.append(final.name)
        local_tmp = _new_local_tmp()
        writer = open_compressor(local_tmp, compression, zstd_bin)

    in_pem = False

    def _handle(text: str, terminated: bool) -> None:
        nonlocal in_pem, redactions, raw_bytes, comp_bytes
        nonlocal part_raw, part_index, local_tmp, writer
        if in_pem:
            if _PEM_END_RE.search(text):
                in_pem = False
            out_line = (REDACTED_KEY + "\n").encode("utf-8")
            _, n = redact_secrets(text)
            redactions += n + 1
            verify_no_unredacted_secrets(out_line.decode())
        elif _PEM_BEGIN_RE.search(text) and not (
                _PEM_END_RE.search(text)):
            in_pem = True
            out_line = (REDACTED_KEY + "\n").encode("utf-8")
            redactions += 1
        else:
            out_line_s, n = redact_secrets(text)
            verify_no_unredacted_secrets(out_line_s)
            out_line = out_line_s.encode("utf-8")
            redactions += n
        if not terminated:
            out_line = out_line.rstrip(b"\n")
            if not out_line:
                return
        digest.update(out_line)
        raw_bytes += len(out_line)
        if part_raw + len(out_line) > max_part_bytes and part_raw > 0:
            _flush_part()
            part_index += 1
            part_raw = 0
        assert writer is not None
        writer.write(out_line)
        part_raw += len(out_line)

    try:
        with open(sess.source, "rb", buffering=CHUNK_BYTES) as fh:
            for raw_line in fh:
                terminated = raw_line.endswith(b"\n")
                if (
                    terminated
                    and not in_pem
                    and part_raw + len(raw_line) <= max_part_bytes
                    and not _FAST_SECRET_HINT_BYTES_RE.search(raw_line)
                ):
                    try:
                        raw_line.decode("utf-8")
                        valid_utf8 = True
                    except UnicodeDecodeError:
                        valid_utf8 = False
                    if valid_utf8:
                        digest.update(raw_line)
                        assert writer is not None
                        writer.write(raw_line)
                        raw_bytes += len(raw_line)
                        part_raw += len(raw_line)
                        continue
                body = raw_line[:-1] if terminated else raw_line
                _handle(body.decode("utf-8", errors="replace")
                        + ("\n" if terminated else ""), terminated)
    except BaseException:
        try:
            assert writer is not None
            writer.close()
        except Exception:
            pass
        try:
            if local_tmp.is_file():
                local_tmp.unlink()
        except OSError:
            pass
        raise
    assert writer is not None
    writer.close()
    final = _publish_blob(local_tmp, dest_dir, _part_name(part_index))
    comp_bytes += final.stat().st_size
    final_names.append(final.name)

    if len(final_names) > 1 and final_names[0] == base:
        # First part used the base name before growth was known; rename it
        # to the canonical .part001 name.
        src0 = dest_dir / base
        dst = dest_dir / f"{sid}.part001{ext}"
        src0.replace(dst)
        final_names[0] = dst.name
    _drop_stale_parts(dest_dir, sid, ext, keep=set(final_names))

    st = sess.source.stat()
    return {
        "provider": provider,
        "session_id": sid,
        "created_month": month,
        "workspace": sess.workspace,
        "model": sess.model,
        "title": sess.title,
        "source_size": st.st_size,
        "source_mtime_ns": st.st_mtime_ns,
        "sanitized_raw_bytes": raw_bytes,
        "compressed_bytes": comp_bytes,
        "redactions": redactions,
        "sanitized_sha256": digest.hexdigest(),
        "parts": sorted(final_names),
    }


def _finalize_part(tmp_path: Path, dest_dir: Path) -> Path:
    name = tmp_path.name
    assert name.endswith(".tmp")
    final = dest_dir / name[:-4]
    os.replace(tmp_path, final)
    return final


# ---------------------------------------------------------------------------
# Gemini worker scratch prompts (wo_*.md, review notes, audit files)
# ---------------------------------------------------------------------------

SCRATCH_SUFFIXES = (".md", ".txt", ".json", ".py", ".sh")
SCRATCH_MAX_FILE_BYTES = 10 * 1024 * 1024


def _scratch_files(uuid: str) -> list[Path]:
    """List admitted scratch text files for one Gemini session uuid."""
    scratch = GEMINI_BRAIN / uuid / "scratch"
    if not scratch.is_dir():
        return []
    out: list[Path] = []
    for path in sorted(scratch.rglob("*")):
        if not path.is_file():
            continue
        if path.suffix not in SCRATCH_SUFFIXES:
            continue
        try:
            if path.stat().st_size >= SCRATCH_MAX_FILE_BYTES:
                continue
        except OSError:
            continue
        out.append(path)
    return out


def _sanitize_text_blob(text: str) -> tuple[str, int]:
    """Redact a whole (possibly multiline) text through the line pipeline."""
    text, total = redact_secrets(text)
    redactions = total
    lines = text.split("\n")
    clean: list[str] = []
    for line in lines:
        red, n = redact_secrets(line)
        verify_no_unredacted_secrets(red)
        clean.append(red)
        redactions += n
    return "\n".join(clean), redactions


def archive_gemini_scratch(uid: str, transcript: Path, out_root: Path,
                           compression: str,
                           zstd_bin: str | None) -> dict | None:
    """Archive ``<uuid>/scratch/**`` worker files; None when no scratch."""
    files = _scratch_files(uid)
    if not files:
        return None
    scratch_root = GEMINI_BRAIN / uid / "scratch"
    month = _month_of(transcript.stat().st_mtime_ns)
    sid = safe_name(f"gemini-{uid}-scratch")
    dest_dir = out_root / "gemini" / month
    dest_dir.mkdir(parents=True, exist_ok=True)
    ext = ".jsonl.zst" if compression == "zst" else ".jsonl.bz2"

    digest = hashlib.sha256()
    redactions = 0
    raw_bytes = 0
    source_size = 0
    source_mtime_ns = 0
    local_tmp = _new_local_tmp()
    writer = open_compressor(local_tmp, compression, zstd_bin, 0)
    try:
        for path in files:
            try:
                st = path.stat()
                source_size += st.st_size
                source_mtime_ns = max(source_mtime_ns, st.st_mtime_ns)
                text = path.read_text(encoding="utf-8", errors="replace")
            except OSError:
                continue
            rel = path.relative_to(scratch_root).as_posix()
            clean, n = _sanitize_text_blob(text)
            redactions += n
            out_line = (json.dumps({"relpath": rel, "content": clean},
                                   ensure_ascii=False) + "\n").encode("utf-8")
            verify_no_unredacted_secrets(out_line.decode("utf-8", "replace"))
            digest.update(out_line)
            raw_bytes += len(out_line)
            writer.write(out_line)
        writer.close()
    except BaseException:
        try:
            writer.close()
        except Exception:
            pass
        try:
            if local_tmp.is_file():
                local_tmp.unlink()
        except OSError:
            pass
        raise
    final = _publish_blob(local_tmp, dest_dir, f"{sid}{ext}")
    return {
        "provider": "gemini",
        "session_id": sid,
        "created_month": month,
        "workspace": JVMGHC_ROOT,
        "model": "scratch",
        "title": "",
        "source_size": source_size,
        "source_mtime_ns": source_mtime_ns,
        "sanitized_raw_bytes": raw_bytes,
        "compressed_bytes": final.stat().st_size,
        "redactions": redactions,
        "sanitized_sha256": digest.hexdigest(),
        "parts": [final.name],
    }


def _drop_stale_parts(dest_dir: Path, sid: str, ext: str, keep: set[str]) -> None:
    for pat in (f"{sid}.part*{ext}",):
        for p in sorted(dest_dir.glob(pat)):
            if p.name not in keep:
                try:
                    p.unlink()
                except OSError:
                    pass


# ---------------------------------------------------------------------------
# Manifest, summary ledger, README, main
# ---------------------------------------------------------------------------

def _manifest_name(compression: str) -> str:
    return ("manifest.jsonl.zst" if compression == "zst"
            else "manifest.jsonl.bz2")


def _load_previous(out_root: Path, compression: str) -> dict[str, dict]:
    """Load prior manifest records keyed by provider:session_id."""
    manifest = out_root / _manifest_name(compression)
    legacy = out_root / "manifest.jsonl.zst"
    if not manifest.is_file() and legacy.is_file():
        manifest = legacy
    if not manifest.is_file():
        return {}
    try:
        raw = decompress_bytes(manifest)
    except Exception:
        return {}
    prev: dict[str, dict] = {}
    for line in raw.decode("utf-8", errors="replace").splitlines():
        line = line.strip()
        if not line:
            continue
        try:
            rec = json.loads(line)
        except json.JSONDecodeError:
            continue
        prev[f"{rec.get('provider')}:{rec.get('session_id')}"] = rec
    return prev


def _write_manifest(out_root: Path, records: list[dict], compression: str,
                    zstd_bin: str | None) -> Path:
    manifest = out_root / _manifest_name(compression)
    lines = "".join(
        json.dumps(r, sort_keys=True, ensure_ascii=False) + "\n" for r in records
    )
    data = lines.encode("utf-8")
    # Compress locally, then publish in one copy: EXDEV-safe for /tmp ->
    # CloudStorage and a single complete upload for the FileProvider.
    local_tmp = _new_local_tmp()
    writer = open_compressor(local_tmp, compression, zstd_bin, len(data))
    try:
        for i in range(0, len(data), CHUNK_BYTES):
            writer.write(data[i:i + CHUNK_BYTES])
        writer.close()
    except BaseException:
        try:
            writer.close()
        except Exception:
            pass
        try:
            if local_tmp.is_file():
                local_tmp.unlink()
        except OSError:
            pass
        raise
    staging = out_root / (manifest.name + ".tmp")
    try:
        shutil.copyfile(str(local_tmp), str(staging))
        os.replace(staging, manifest)
    finally:
        try:
            local_tmp.unlink()
        except OSError:
            pass
    stale = out_root / _manifest_name(
        "bz2" if compression == "zst" else "zst")
    if stale.is_file():
        try:
            stale.unlink()
        except OSError:
            pass
    return manifest


def _write_summary(out_root: Path, records: list[dict]) -> dict:
    by_provider: dict[str, dict[str, int]] = {}
    total_raw = 0
    total_comp = 0
    total_red = 0
    index: dict[str, dict] = {}
    for r in records:
        p = r["provider"]
        b = by_provider.setdefault(p, {"sessions": 0, "raw_bytes": 0,
                                       "compressed_bytes": 0})
        b["sessions"] += 1
        b["raw_bytes"] += r["sanitized_raw_bytes"]
        b["compressed_bytes"] += r["compressed_bytes"]
        total_raw += r["sanitized_raw_bytes"]
        total_comp += r["compressed_bytes"]
        total_red += r["redactions"]
        index[f"{r['provider']}:{r['session_id']}"] = {
            "source_size": r["source_size"],
            "source_mtime_ns": r["source_mtime_ns"],
            "parts": r["parts"],
            "compressed_bytes": r["compressed_bytes"],
            "sanitized_sha256": r["sanitized_sha256"],
        }
    summary = {
        "total_sessions": len(records),
        "total_raw_bytes": total_raw,
        "total_compressed_bytes": total_comp,
        "compression_ratio": (total_comp / total_raw) if total_raw else 0.0,
        "total_redactions": total_red,
        "providers": by_provider,
        "sync_index": index,
    }
    tmp = out_root / "summary.json.tmp"
    tmp.write_text(json.dumps(summary, indent=2, sort_keys=True) + "\n",
                   encoding="utf-8")
    os.replace(tmp, out_root / "summary.json")
    return summary


README_TEXT = """# jvm-ghc-agent-logs — sanitized jvm-ghc transcript archive (Google Drive)

This directory holds compressed copies of jvm-ghc development chat
transcripts across agent CLIs (claude, codex, gemini, muse, grok, opencode),
plus Gemini worker `scratch/` prompt and audit files, kept current with
`make archive-agent-logs`. It lives out-of-repo on Google Drive
(`moritz.angermann@gmail.com`, `My Drive/jvm-ghc-agent-logs/`); the Git
repository itself carries zero log blobs, only code, docs, and the
lightweight receipt `docs/reports/agent-logs-gdrive-receipt.json`.

Layout: `<provider>/<YYYY-MM>/<safe_session_id>.jsonl.zst`
(or `.jsonl.bz2` when zstd is unavailable). Sessions whose sanitized form
is larger than 200 MB are split on newline boundaries into
`<safe_session_id>.part001.jsonl.zst` sequences so each blob stays small.
Gemini worker files land beside transcripts as
`gemini/<YYYY-MM>/<uuid>.scratch.jsonl.zst` (`{"relpath", "content"}` per
line, redacted through the same pipeline).

Ledger: `manifest.jsonl.zst` carries one JSON record per session (provider,
session id, month, workspace, model, title, sizes, redaction count,
sanitized SHA-256, part list). `summary.json` carries per-provider totals
plus a sync index; re-running the script skips unchanged sessions quickly.

Project isolation: only sessions whose workspace is the jvm-ghc checkout
or a jvm-ghc worktree are admitted. Other projects are never archived.

Secret scrubbing: tokens, auth headers, credential assignments, JSON
credential fields, and PEM private keys are replaced with
`<REDACTED_SECRET>` markers during streaming; a post-scrub verifier refuses
to write any blob that still carries a raw secret marker.

Inspecting logs: list sessions with the manifest, then pipe a blob to
stdout or search it without unpacking to disk.

    zstdcat claude/2026-11/<session>.jsonl.zst | head
    zstdgrep -i "pattern" */*/*.jsonl.zst | head

With bz2 blobs, use `bzcat` and `bzgrep` instead.

Refresh: `python3 scripts/archive_agent_transcripts.py`
(`--jobs 4` compresses files in parallel; `--compression bz2` forces
the bz2 fallback explicitly). Writes are EXDEV-safe: blobs compress to a
local `/tmp` file first, then publish to Drive in one complete copy.
"""


def _write_readme(out_root: Path) -> None:
    target = out_root / "README.md"
    if target.is_file() and target.read_text(
            encoding="utf-8", errors="replace") == README_TEXT:
        return
    tmp = out_root / "README.md.tmp"
    tmp.write_text(README_TEXT, encoding="utf-8")
    os.replace(tmp, target)


def _resolve_out_dir(explicit: str | None) -> tuple[Path, bool]:
    """Resolve the archive destination.

    Returns ``(out_root, is_default)``. ``--out-dir`` wins, then
    ``GHC_JVM_AGENT_LOGS_DIR``, then the Google Drive default. The Drive
    mount is verified fail-closed whenever the caller relies on the
    default: a missing mount raises instead of creating a fake local
    directory that would silently swallow the archive.
    """
    if explicit is not None:
        return Path(explicit), False
    env = os.environ.get("GHC_JVM_AGENT_LOGS_DIR")
    if env:
        return Path(env), False
    if not DEFAULT_GDRIVE_MOUNT.is_dir():
        raise RuntimeError(
            f"Google Drive mount {DEFAULT_GDRIVE_MOUNT} is not available; "
            "refusing to archive. Mount Drive or pass --out-dir explicitly."
        )
    return DEFAULT_OUT_DIR, True


def _write_receipt(path: Path, *, compression: str, summary: dict,
                   manifest_path: Path) -> Path:
    """Write the lightweight in-repo JSON receipt (< 2 KB, no secrets)."""
    try:
        manifest_sha256 = hashlib.sha256(
            manifest_path.read_bytes()).hexdigest()
    except OSError:
        manifest_sha256 = ""
    receipt = {
        "schema_version": 1,
        "account": GDRIVE_ACCOUNT,
        "gdrive_folder": GDRIVE_FOLDER,
        "last_sync_utc": datetime.now(timezone.utc).strftime(
            "%Y-%m-%dT%H:%M:%SZ"),
        "compression": compression,
        "total_sessions": summary["total_sessions"],
        "total_raw_bytes": summary["total_raw_bytes"],
        "total_compressed_bytes": summary["total_compressed_bytes"],
        "compression_ratio": summary["compression_ratio"],
        "redactions": summary["total_redactions"],
        "manifest_sha256": manifest_sha256,
        "providers": summary["providers"],
    }
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_suffix(path.suffix + ".tmp")
    tmp.write_text(json.dumps(receipt, indent=2, sort_keys=True) + "\n",
                   encoding="utf-8")
    os.replace(tmp, path)
    return path


def sync_stage_shards_to_dest(
    stage_root: Path,
    dest_root: Path,
    records: list[dict],
    manifest_path: Path,
    max_shard_bytes: int = MAX_SHARD_TAR_BYTES,
) -> dict[str, dict]:
    """Pack per-session .zst/.bz2 blobs from local SSD stage_root into monthly
    .tar shard containers on dest_root (e.g. macOS CloudStorage Google Drive),
    avoiding thousands of per-file CloudStorage RPCs. Only modified shards are
    rewritten.
    """
    shards_dir = dest_root / "shards"
    shards_dir.mkdir(parents=True, exist_ok=True)
    idx_path = dest_root / "shards-index.json"
    prev_idx: dict[str, dict] = {}
    if idx_path.is_file():
        try:
            prev_idx = json.loads(idx_path.read_text(encoding="utf-8"))
        except Exception:
            prev_idx = {}

    groups: dict[tuple[str, str], list[dict]] = {}
    for r in records:
        groups.setdefault((r["provider"], r["created_month"]), []).append(r)

    new_idx: dict[str, dict] = {}
    for (provider, month), recs in sorted(groups.items()):
        key = f"{provider}-{month}"
        h = hashlib.sha256()
        member_paths: list[tuple[str, Path, int]] = []
        for r in sorted(recs, key=lambda x: x["session_id"]):
            for part in r["parts"]:
                p = stage_root / provider / month / part
                if not p.is_file():
                    continue
                sz = p.stat().st_size
                h.update(f"{part}:{r['sanitized_sha256']}:{sz}\n".encode("utf-8"))
                member_paths.append((f"{provider}/{month}/{part}", p, sz))
        digest = h.hexdigest()
        old_entry = prev_idx.get(key)
        if (
            isinstance(old_entry, dict)
            and old_entry.get("digest") == digest
            and old_entry.get("tars")
            and all((shards_dir / t).is_file() for t in old_entry["tars"])
        ):
            new_idx[key] = old_entry
            continue

        # Partition members into <= max_shard_bytes tar volumes.
        bins: list[list[tuple[str, Path]]] = []
        cur_bin: list[tuple[str, Path]] = []
        cur_bytes = 0
        for arcname, p, sz in member_paths:
            if cur_bin and cur_bytes + sz > max_shard_bytes:
                bins.append(cur_bin)
                cur_bin = []
                cur_bytes = 0
            cur_bin.append((arcname, p))
            cur_bytes += sz
        if cur_bin:
            bins.append(cur_bin)

        tar_names: list[str] = []
        for idx, b in enumerate(bins, 1):
            tname = (f"{key}.tar" if len(bins) == 1
                     else f"{key}.part{idx:02d}.tar")
            local_tar = _new_local_tmp()
            try:
                with tarfile.open(local_tar, "w") as tf:
                    for arcname, p in b:
                        tf.add(str(p), arcname=arcname)
                _publish_blob(local_tar, shards_dir, tname)
            finally:
                try:
                    if local_tar.is_file():
                        local_tar.unlink()
                except OSError:
                    pass
            tar_names.append(tname)

        for stale in shards_dir.glob(f"{key}*.tar"):
            if stale.name not in tar_names:
                try:
                    stale.unlink()
                except OSError:
                    pass

        new_idx[key] = {
            "digest": digest,
            "sessions": len(recs),
            "members": len(member_paths),
            "tars": tar_names,
        }

    # Copy top-level metadata files atomically.
    for meta_src in (manifest_path, stage_root / "summary.json", stage_root / "README.md"):
        if meta_src.is_file():
            tmp_copy = _new_local_tmp()
            shutil.copyfile(str(meta_src), str(tmp_copy))
            _publish_blob(tmp_copy, dest_root, meta_src.name)

    idx_tmp = dest_root / "shards-index.json.tmp"
    idx_tmp.write_text(json.dumps(new_idx, indent=2, sort_keys=True) + "\n",
                       encoding="utf-8")
    os.replace(idx_tmp, idx_path)
    return new_idx


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--jobs", type=int, default=4)
    ap.add_argument("--compression", choices=("zst", "bz2"), default=None)
    ap.add_argument("--max-part-bytes", type=int, default=MAX_RAW_PART_BYTES)
    ap.add_argument("--out-dir", default=None,
                    help="Archive destination; defaults to Google Drive "
                    "My Drive/jvm-ghc-agent-logs/ (env GHC_JVM_AGENT_LOGS_DIR)")
    ap.add_argument("--stage-dir", default=None,
                    help="Local SSD stage directory when bundling shards to "
                    "CloudStorage (default ~/.cache/ghc-jvm/agent-logs-stage)")
    ap.add_argument("--bundle-shards", action="store_true",
                    help="Pack per-session blobs into monthly .tar shards in "
                    "--out-dir (enabled automatically on CloudStorage mounts)")
    ap.add_argument("--receipt", default=str(DEFAULT_RECEIPT),
                    help="Lightweight in-repo JSON receipt path")
    ap.add_argument("--no-receipt", action="store_true",
                    help="Skip writing the receipt (unit tests)")
    args = ap.parse_args(argv)

    dest_root, _is_default = _resolve_out_dir(args.out_dir)
    dest_root.mkdir(parents=True, exist_ok=True)
    use_stage = args.bundle_shards or ("/Library/CloudStorage/" in str(dest_root))
    if use_stage:
        out_root = Path(args.stage_dir) if args.stage_dir else DEFAULT_STAGE_DIR
        out_root.mkdir(parents=True, exist_ok=True)
    else:
        out_root = dest_root

    zstd_bin = find_zstd()
    compression = args.compression or ("zst" if zstd_bin else "bz2")
    if compression == "zst" and not zstd_bin:
        print("zstd not found; falling back to bz2", file=sys.stderr)
        compression = "bz2"

    sessions: list[Session] = []
    for fn in (discover_claude, discover_codex, discover_gemini,
               discover_muse, discover_grok, discover_opencode):
        try:
            sessions.extend(fn())
        except Exception as exc:  # one broken store must not stop the rest
            print(f"warning: {fn.__name__} failed: {exc}", file=sys.stderr)

    # Deduplicate identical (provider, session_id): keep the first path.
    uniq: dict[str, Session] = {}
    for s in sessions:
        uniq.setdefault(f"{s.provider}:{s.session_id}", s)
    sessions = sorted(uniq.values(), key=lambda s: (s.provider, s.session_id))

    prev = _load_previous(out_root, compression)
    records: list[dict] = []
    pending: list[Session] = []
    for s in sessions:
        key = f"{s.provider}:{s.session_id}"
        old = prev.get(key)
        if old is not None:
            try:
                st = s.source.stat()
            except OSError:
                continue
            if (old.get("source_size") == st.st_size
                    and old.get("source_mtime_ns") == st.st_mtime_ns
                    and _outputs_present(out_root, old)):
                records.append(old)
                continue
        pending.append(s)

    if pending:
        done_since_ckpt = 0
        pool_cls = (concurrent.futures.ProcessPoolExecutor if _is_default
                    else concurrent.futures.ThreadPoolExecutor)
        with pool_cls(max_workers=max(1, args.jobs)) as pool:
            futs = {pool.submit(process_session, s, out_root, compression,
                                zstd_bin, args.max_part_bytes): s
                    for s in pending}
            for fut in concurrent.futures.as_completed(futs):
                s = futs[fut]
                try:
                    records.append(fut.result())
                    done_since_ckpt += 1
                    if done_since_ckpt >= 100:
                        done_since_ckpt = 0
                        snap = sorted(records, key=lambda r: (r["provider"], r["session_id"]))
                        _write_manifest(out_root, snap, compression, zstd_bin)
                        _write_summary(out_root, snap)
                except Exception as exc:
                    print(f"warning: skipping {s.provider}:{s.session_id}:"
                          f" {exc}", file=sys.stderr)

    # Gemini worker scratch files ride alongside transcripts.
    gemini_uids: dict[str, Path] = {}
    for s in sessions:
        if (s.provider == "gemini" and s.session_id.startswith("gemini-")
                and not s.session_id.endswith("-scratch")):
            gemini_uids.setdefault(s.session_id[len("gemini-"):], s.source)
    for uid in sorted(gemini_uids):
        transcript = gemini_uids[uid]
        sid = safe_name(f"gemini-{uid}-scratch")
        key = f"gemini:{sid}"
        old = prev.get(key)
        try:
            if old is not None and _outputs_present(out_root, old):
                files = _scratch_files(uid)
                if files:
                    size = 0
                    mtime = 0
                    for p in files:
                        try:
                            st = p.stat()
                        except OSError:
                            continue
                        size += st.st_size
                        mtime = max(mtime, st.st_mtime_ns)
                    if (old.get("source_size") == size
                            and old.get("source_mtime_ns") == mtime):
                        records.append(old)
                        continue
            rec = archive_gemini_scratch(uid, transcript, out_root,
                                         compression, zstd_bin)
        except Exception as exc:
            print(f"warning: skipping gemini:{sid} scratch: {exc}",
                  file=sys.stderr)
            continue
        if rec is not None:
            records.append(rec)

    records.sort(key=lambda r: (r["provider"], r["session_id"]))
    manifest_path = _write_manifest(out_root, records, compression, zstd_bin)
    summary = _write_summary(out_root, records)
    _write_readme(out_root)
    if use_stage and out_root != dest_root:
        sync_stage_shards_to_dest(out_root, dest_root, records, manifest_path)
    if not args.no_receipt:
        _write_receipt(Path(args.receipt), compression=compression,
                       summary=summary, manifest_path=manifest_path)
    print(f"archived {summary['total_sessions']} sessions "
          f"({summary['total_raw_bytes']} raw bytes -> "
          f"{summary['total_compressed_bytes']} compressed bytes, "
          f"{sum(v['sessions'] for v in summary['providers'].values())}"
          f" across {len(summary['providers'])} providers)")
    return 0


def _outputs_present(out_root: Path, rec: dict) -> bool:
    try:
        month = rec["created_month"]
        provider = rec["provider"]
        for part in rec["parts"]:
            if not (out_root / provider / month / part).is_file():
                return False
        return bool(rec["parts"])
    except (KeyError, TypeError):
        return False


if __name__ == "__main__":
    raise SystemExit(main())
