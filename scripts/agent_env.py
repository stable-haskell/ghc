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
    # L1, review round 1 + wrapper survey. MACOSX_DEPLOYMENT_TARGET is set to
    # 14.0 in both the direnv and `nix develop` shells and IS read by the cc
    # wrapper (add-flags.sh) and add-local-ldflags-before.sh. It was dropped,
    # and that was invisible only because the wrapper's baked default is also
    # 14.0 -- measured identical `-mmacos-version-min=14.0`. If the shell ever
    # pins a different deployment target, a child would silently revert to the
    # default. It is toolchain identity, exactly like NIX_LDFLAGS.
    "MACOSX_DEPLOYMENT_TARGET",
    "GHC0",
    "GHC_JVM_PROFILE",
    "GHC_JVM_SRC",
    "PYTHONPATH",
    "TZ",
    # B2, round B2. Freeze §10 varies PYTHONHASHSEED, but sanitize_env dropped
    # it, so the dimension reached the driver and stopped there (measured:
    # parent 7, child None, while LC_ALL, TZ and TMPDIR survived). The driver's
    # validator step IS Python (`sys.executable -m jstg2`), so keeping the name
    # is what makes the declared dimension reach a build step. It is a
    # determinism control, not ambient influence: no artifact producer is
    # Python, so it cannot change a digest.
    "PYTHONHASHSEED",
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
# L1, review round 1. This said "a closed set defined by POSIX". Measured:
# POSIX and the darwin SDK 14.4 locale.h define SEVEN (LC_ALL, LC_COLLATE,
# LC_CTYPE, LC_MONETARY, LC_NUMERIC, LC_TIME, LC_MESSAGES); the other six are
# GNU extensions present in glibc 2.42 bits/locale.h. The set below is exactly
# glibc's thirteen -- complete for glibc, a strict superset for darwin -- but
# "defined by POSIX" was the wrong attribution for six of them.
KEEP_LC_EXACT = frozenset({
    "LC_ALL", "LC_COLLATE", "LC_CTYPE", "LC_MESSAGES", "LC_MONETARY",
    "LC_NUMERIC", "LC_TIME", "LC_PAPER", "LC_NAME", "LC_ADDRESS",
    "LC_TELEPHONE", "LC_MEASUREMENT", "LC_IDENTIFICATION",
})

# The Nix/stdenv variables kept for the pinned toolchain, enumerated rather than
# matched by prefix. test_env_nix_toolchain.py establishes by controlled
# experiment that removing NIX_LDFLAGS, NIX_LDFLAGS_FOR_TARGET and
# NIX_CFLAGS_COMPILE reproduces `ld: library not found for -liconv`, and that
# the wrapper only applies NIX_LDFLAGS when its per-target marker is present.
#
# L1, review round 1. An earlier comment called this "the toolchain variables
# actually present in the pinned shell ... as the Nix cc/bintools wrappers read
# it". Both halves overstated. Measured against the pinned
# clang-wrapper-21.1.8 and cctools-binutils-darwin-wrapper-1010.6 scripts:
#   * NINE of the names below are never read by those wrappers at all --
#     NIX_PATH, NIX_SSL_CERT_FILE, NIX_PROFILES, NIX_USER_PROFILE_DIR,
#     NIX_BUILD_CORES, NIX_CC, NIX_BINTOOLS, NIX_APPLE_SDK_VERSION,
#     NIX_NO_SELF_RPATH. They are Nix/stdenv identity, kept deliberately.
#     NIX_CC and NIX_BINTOOLS are setup-hook OUTPUTS, not wrapper inputs.
#   * FOUR are absent from both live shells: NIX_CFLAGS_COMPILE_FOR_TARGET,
#     NIX_LDFLAGS_FOR_TARGET, NIX_LDFLAGS_BEFORE, NIX_CFLAGS_LINK. All four are
#     genuine wrapper inputs; the _FOR_TARGET pair is read only under a TARGET
#     marker this shell does not set.
# The wrapper inputs deliberately NOT kept -- NIX_DEBUG, NIX_ENFORCE_PURITY,
# NIX_CC/LD_USE_RESPONSE_FILE, NIX_SET_BUILD_ID, NIX_BUILD_ID_STYLE,
# NIX_CFLAGS_COMPILE_BEFORE, NIX_CXXSTDLIB_COMPILE/LINK, NIX_LDFLAGS_AFTER,
# NIX_DYNAMIC_LINKER and the *_WRAPPER_FLAGS_SET_* guards -- are unset in this
# shell, and for each of them dropping is the safe direction. The FLAGS_SET
# guards especially: a stale inherited "1" would make the wrapper SKIP
# add-flags.sh and lose NIX_LDFLAGS entirely, so keeping them would be a bug.
# Verified by controlled experiment: a C link against -liconv and a C++ compile
# produce byte-identical wrapper flags under the full environment and under
# sanitize_env()'s output.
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


# M-D, review round 2. The drift guard asserted that EVERY live NIX_ name
# survives, with a hardcoded {"NIX_GCROOT"} escape. That fails on any host
# setting NIX_CONFIG or NIX_REMOTE -- and NIX_CONFIG is the credential vector
# R02 exists to strip, so the guard would have pressured the allowlist toward
# re-admitting it. The exclusions are named here instead, so the guard checks
# the claim "kept, or deliberately excluded for a stated reason" rather than
# "kept".
DELIBERATELY_EXCLUDED = {
    # Carries `access-tokens = ...` in its VALUE. This is R02's finding.
    "NIX_CONFIG",
    # Daemon socket/URI. Ambient influence over which store a child talks to.
    "NIX_REMOTE",
    # `nix develop` internal: the env derivation path. Not a wrapper input.
    "NIX_GCROOT",
    # Read only by badPath() under NIX_ENFORCE_PURITY, which is never set in a
    # shell; direnv strips NIX_BUILD_TOP anyway.
    "NIX_ENFORCE_PURITY",
    # Diagnostic only: >=1 prints flags, >=7 sets -x. No output change.
    "NIX_DEBUG",
    # Intra-wrapper handoff guards. A stale inherited "1" would make the wrapper
    # SKIP add-flags.sh and lose NIX_LDFLAGS entirely, so keeping them is a bug.
    # Matched by prefix because they are salted with the target triple.
}
DELIBERATELY_EXCLUDED_PREFIXES = (
    "NIX_CC_WRAPPER_FLAGS_SET_",
    "NIX_BINTOOLS_WRAPPER_FLAGS_SET_",
    "NIX_LINK_TYPE_",
)


def deliberately_excluded(name: str) -> bool:
    """True for a NIX_ name dropped on purpose, with the reason recorded above."""
    return name in DELIBERATELY_EXCLUDED or name.startswith(DELIBERATELY_EXCLUDED_PREFIXES)


def keeps_by_family(name: str) -> bool:
    """True for a name whose family is allowed. Deny patterns still run first."""
    if name in KEEP_LC_EXACT or name in KEEP_NIX_EXACT:
        return True
    return bool(KEEP_NIX_MARKER.match(name))


# Note [B3 precompiled deny patterns]: ``matches_deny`` used to call
# ``re.search(pat.upper(), upper)`` per (env key, pattern), recompiling
# every deny pattern for every key in the environment (O(keys x patterns)
# compilations) and rebuilding ``pat.upper()`` each time. The default
# patterns are compiled once at import; any caller-supplied pattern is
# compiled once per process via ``_deny_re`` (keyed by the uppercased
# pattern, which is the exact string the search runs). ``re.compile(pat).
# search(upper)`` is byte-identical to ``re.search(pat, upper)`` with no
# flags, and ``patterns is DEFAULT_DENY_PATTERNS`` keeps the hot path a
# straight tuple scan for the in-repo callers that pass the tuple itself.
_DENY_RES = tuple(re.compile(pat.upper()) for pat in DEFAULT_DENY_PATTERNS)
_DENY_RE_CACHE: dict[str, re.Pattern[str]] = {
    pat.upper(): rx for pat, rx in zip(DEFAULT_DENY_PATTERNS, _DENY_RES)
}


def _deny_re(pattern: str) -> re.Pattern[str]:
    """Compile-once accessor for a deny pattern (uppercased, then cached)."""
    key = pattern.upper()
    rx = _DENY_RE_CACHE.get(key)
    if rx is None:
        rx = re.compile(key)
        _DENY_RE_CACHE[key] = rx
    return rx


def matches_deny(name: str, patterns: tuple[str, ...] | list[str]) -> bool:
    upper = name.upper()
    if patterns is DEFAULT_DENY_PATTERNS:
        for rx in _DENY_RES:
            if rx.search(upper):
                return True
        return False
    for pat in patterns:
        if _deny_re(pat).search(upper):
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
    # Compile the deny list once per call (not once per key): the per-key
    # loop below is then pure O(1) cache-hit searches (see Note [B3 ...]).
    compiled = [_deny_re(pat) for pat in patterns]
    out: dict[str, str] = {}
    for key, value in src.items():
        upper = key.upper()
        denied = False
        for rx in compiled:
            if rx.search(upper):
                denied = True
                break
        if denied:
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
