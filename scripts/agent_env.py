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
    "DEVELOPER_DIR",
    "SDKROOT",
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


# 2026-09-04: kept by PREFIX, not by exact name. The Nix cc/bintools wrapper
# markers are salted with the target triple --
# NIX_CC_WRAPPER_TARGET_HOST_arm64_apple_darwin,
# NIX_BINTOOLS_WRAPPER_TARGET_HOST_arm64_apple_darwin -- so an exact-match set
# cannot name them, and a first attempt that added the bare stems silently kept
# NIX_LDFLAGS while still dropping the markers. The wrapper only APPLIES
# NIX_LDFLAGS when its marker is present, so that fixed nothing: the Goal 0001
# oracle capture still failed with "ld: library not found for -liconv".
# Controlled: NIX_LDFLAGS present with both markers removed -> exit 1 and that
# exact error; markers present -> exit 0.
#
# These variables are the pinned toolchain's identity, not ambient influence.
# Deny patterns are still evaluated FIRST, so a NIX_-prefixed name matching
# SECRET/API_KEY/TOKEN/PASSWORD is still stripped.
# R02, Goal 0021. This was `KEEP_PREFIXES = ("NIX_", "LC_")`: any name under
# either prefix was kept unless it happened to match a deny pattern. Those
# patterns cover ACCESS_TOKEN, AUTH_TOKEN, GITHUB_TOKEN and GITLAB_TOKEN but not
# a bare TOKEN, so NIX_TOKEN and LC_TOKEN were both inherited -- while the
# comment above promised that "a NIX_-prefixed name matching
# SECRET/API_KEY/TOKEN/PASSWORD is still stripped". The promise was false for
# exactly the names an attacker would choose, and NIX_CONFIG carries
# `access-tokens = ...` in its VALUE, which no name pattern can see at all.
#
# A prefix is not the property. The properties are "the pinned toolchain's
# identity as the Nix cc/bintools wrappers read it" and "the POSIX locale
# categories", and both are nameable. They are named here instead.
#
# The locale categories are a closed set defined by POSIX, so enumerating them
# is the property, not a proxy for it.
KEEP_LC_EXACT = frozenset({
    "LC_ALL", "LC_COLLATE", "LC_CTYPE", "LC_MESSAGES", "LC_MONETARY",
    "LC_NUMERIC", "LC_TIME", "LC_PAPER", "LC_NAME", "LC_ADDRESS",
    "LC_TELEPHONE", "LC_MEASUREMENT", "LC_IDENTIFICATION",
})

# The toolchain variables actually present in the pinned shell, enumerated
# rather than matched by prefix. test_env_nix_toolchain.py establishes by
# controlled experiment that removing NIX_LDFLAGS, NIX_LDFLAGS_FOR_TARGET and
# NIX_CFLAGS_COMPILE reproduces `ld: library not found for -liconv`, and that
# the wrapper only applies NIX_LDFLAGS when its per-target marker is present.
KEEP_NIX_EXACT = frozenset({
    "NIX_PATH", "NIX_SSL_CERT_FILE", "NIX_STORE", "NIX_PROFILES",
    "NIX_USER_PROFILE_DIR", "NIX_BUILD_CORES", "NIX_BUILD_TOP",
    "NIX_CC", "NIX_BINTOOLS", "NIX_APPLE_SDK_VERSION",
    "NIX_CFLAGS_COMPILE", "NIX_CFLAGS_COMPILE_FOR_TARGET",
    "NIX_CFLAGS_LINK", "NIX_LDFLAGS", "NIX_LDFLAGS_FOR_TARGET",
    "NIX_LDFLAGS_BEFORE", "NIX_HARDENING_ENABLE", "NIX_ENFORCE_NO_NATIVE",
    "NIX_DONT_SET_RPATH", "NIX_DONT_SET_RPATH_FOR_BUILD",
    "NIX_NO_SELF_RPATH", "NIX_IGNORE_LD_THROUGH_GCC",
})

# The wrapper markers are salted with the target triple --
# NIX_CC_WRAPPER_TARGET_HOST_arm64_apple_darwin -- so an exact set cannot name
# them. This pattern names their SHAPE, which is as narrow as the property
# allows: a known wrapper family, a known role, and a triple.
KEEP_NIX_MARKER = re.compile(
    r"^NIX_(?:CC|BINTOOLS|PKG_CONFIG)_WRAPPER_TARGET_"
    r"(?:HOST|BUILD|TARGET)_[A-Za-z0-9_]+$"
)


def keeps_by_family(name: str) -> bool:
    """True for a name whose family is allowed. Deny patterns still run first."""
    if name in KEEP_LC_EXACT or name in KEEP_NIX_EXACT:
        return True
    return bool(KEEP_NIX_MARKER.match(name))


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
        if key in KEEP or keeps_by_family(key):
            out[key] = value
    if home is not None:
        out["HOME"] = home
        out["XDG_CONFIG_HOME"] = os.path.join(home, ".config")
        out["XDG_CACHE_HOME"] = os.path.join(home, ".cache")
        out["GNUPGHOME"] = os.path.join(home, ".gnupg-disabled")
    out.pop("SSH_AUTH_SOCK", None)
    out.pop("SSH_AGENT_PID", None)
    return out
