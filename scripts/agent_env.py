#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Sanitize child environments so credentials never enter worktrees."""
from __future__ import annotations

import os
import re
from typing import Mapping

DEFAULT_DENY_PATTERNS = (
    r"API[_-]?KEY",
    r"ACCESS[_-]?TOKEN",
    r"AUTH[_-]?TOKEN",
    r"SECRET",
    r"PASSWORD",
    r"PRIVATE[_-]?KEY",
    r"SSH_AUTH_SOCK",
    r"SSH_AGENT_PID",
    r"^SSH_KEY",
    r"GITHUB_TOKEN",
    r"^GH_TOKEN$",
    r"GITLAB_TOKEN",
    r"GITLAB_PRIVATE_TOKEN",
    r"^AWS_",
    r"GOOGLE_APPLICATION_CREDENTIALS",
    r"OPENAI_",
    r"ANTHROPIC_",
    r"XAI_API",
    r"GROK_API",
    r"CACHIX_AUTH",
    r"NIX_USER_CONF",
    r"BROWSER",
    r"CHROME_",
    r"GNUPGHOME",
)

KEEP = {
    "PATH",
    "HOME",
    "USER",
    "LOGNAME",
    "LANG",
    "LC_ALL",
    "LC_CTYPE",
    "TERM",
    "TMPDIR",
    "TMP",
    "TEMP",
    "NIX_PATH",
    "NIX_SSL_CERT_FILE",
    "SSL_CERT_FILE",
    "JAVA_HOME",
    "GHC0",
    "GHC_JVM_PROFILE",
    "GHC_JVM_SRC",
    "PYTHONPATH",
    "TZ",
    "PWD",
    "SHLVL",
    "_",
}


def matches_deny(name: str, patterns: tuple[str, ...] | list[str]) -> bool:
    upper = name.upper()
    for pat in patterns:
        if re.search(pat.upper(), upper):
            return True
    return False


def sanitize_env(
    env: Mapping[str, str] | None = None,
    extra_deny: list[str] | None = None,
    home: str | None = None,
) -> dict[str, str]:
    src = dict(os.environ if env is None else env)
    patterns = list(DEFAULT_DENY_PATTERNS)
    if extra_deny:
        patterns.extend(extra_deny)
    out: dict[str, str] = {}
    for key, value in src.items():
        if matches_deny(key, patterns):
            continue
        if key in KEEP or key.startswith("LC_"):
            out[key] = value
    if home is not None:
        out["HOME"] = home
        out["XDG_CONFIG_HOME"] = os.path.join(home, ".config")
        out["XDG_CACHE_HOME"] = os.path.join(home, ".cache")
        out["GNUPGHOME"] = os.path.join(home, ".gnupg-disabled")
    out.pop("SSH_AUTH_SOCK", None)
    out.pop("SSH_AGENT_PID", None)
    return out
